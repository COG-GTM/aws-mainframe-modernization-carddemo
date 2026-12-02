package com.carddemo.batch.posttran;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.common.cobol.CodePage;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import org.junit.jupiter.api.Test;

/** CBTRN02C 1500-VALIDATE-TRAN and 2000-POST-TRANSACTION against in-memory posting services. */
class PostTranPostingTest {

    static final LocalDateTime NOW = LocalDateTime.of(2022, 7, 18, 1, 2, 3, 456_000_000);

    /** Idempotent by TRAN-ID like the services: same content replays, other content conflicts. */
    static final class FakeServices implements PostingServices {
        final Map<String, CardAccount> cards = new HashMap<>();
        final Map<String, Posting> transactions = new HashMap<>();
        final Map<String, BigDecimal> accountPosts = new HashMap<>();
        final List<String> calls = new ArrayList<>();
        boolean failAccount;

        @Override
        public Optional<CardAccount> cardAccount(String cardNum) {
            return Optional.ofNullable(cards.get(cardNum));
        }

        @Override
        public Optional<Long> postedAccount(String tranId) {
            return Optional.ofNullable(transactions.get(tranId)).map(Posting::acctId);
        }

        @Override
        public void postTransaction(Posting p) {
            calls.add("TRAN " + p.tranId());
            Posting stored = transactions.putIfAbsent(p.tranId(), p);
            if (stored != null && !stored.amt().equals(p.amt())) {
                throw new PostingConflictException(p.tranId(), "409");
            }
        }

        @Override
        public void postAccount(String tranId, long acctId, BigDecimal amt) {
            calls.add("ACCT " + tranId);
            if (failAccount) {
                throw new IllegalStateException("account-service is down");
            }
            accountPosts.putIfAbsent(tranId, amt);
        }
    }

    static PostTranPosting.Staged staged(String tranId, String card, String amt, String origTs) {
        return new PostTranPosting.Staged(7L, 1, new byte[350], tranId, "01", (short) 1, "POS TERM", "Purchase",
                new BigDecimal(amt), 800000000L, "Shop", "Town", "12345", card, origTs);
    }

    static FakeServices services() {
        FakeServices s = new FakeServices();
        s.cards.put("4859452612877065", new PostingServices.CardAccount(1L, true, new BigDecimal("100.00"),
                new BigDecimal("50.00"), new BigDecimal("10.00"), "2025-05-20"));
        s.cards.put("0000000000000002", new PostingServices.CardAccount(2L, false, null, null, null, null));
        return s;
    }

    @Test
    void aValidTransactionPostsTcatbalAndTransactBeforeTheAccount() {
        FakeServices s = services();
        PostTranPosting.Validation v = new PostTranPosting(s).process(
                staged("T1", "4859452612877065", "60.00", "2022-06-10 19:27:53.000000"), NOW);

        assertThat(v.reason()).isZero();
        assertThat(s.calls).containsExactly("TRAN T1", "ACCT T1");
        assertThat(s.transactions.get("T1").procTs()).isEqualTo("2022-07-18-01.02.03.450000");
        assertThat(s.transactions.get("T1").acctId()).isEqualTo(1L);
    }

    @Test
    void eachRejectPathGetsTheCobolCodeAndText() {
        FakeServices s = services();
        PostTranPosting p = new PostTranPosting(s);

        assertThat(p.process(staged("T1", "9999999999999999", "1.00", "2022-06-10 x"), NOW))
                .isEqualTo(new PostTranPosting.Validation(100, "INVALID CARD NUMBER FOUND"));
        assertThat(p.process(staged("T2", "0000000000000002", "1.00", "2022-06-10 x"), NOW))
                .isEqualTo(new PostTranPosting.Validation(101, "ACCOUNT RECORD NOT FOUND"));
        assertThat(p.process(staged("T3", "4859452612877065", "60.01", "2022-06-10 x"), NOW))
                .isEqualTo(new PostTranPosting.Validation(102, "OVERLIMIT TRANSACTION"));
        assertThat(p.process(staged("T4", "4859452612877065", "60.01", "2025-05-21 x"), NOW).reason())
                .as("103 overwrites 102").isEqualTo(103);
        assertThat(s.calls).isEmpty();
    }

    @Test
    void anAlreadyPostedTranIdIsReplayedWithoutValidation() {
        FakeServices s = services();
        PostTranPosting p = new PostTranPosting(s);
        s.failAccount = true;
        assertThatThrownBy(() -> p.process(staged("T1", "4859452612877065", "60.00", "2022-06-10 x"), NOW))
                .hasMessageContaining("down");
        s.failAccount = false;
        // the account is now over the limit for a fresh validation, but T1 is already posted: replay completes it
        s.cards.put("4859452612877065", new PostingServices.CardAccount(1L, true, BigDecimal.ZERO, BigDecimal.ZERO,
                BigDecimal.ZERO, "2000-01-01"));

        assertThat(p.process(staged("T1", "4859452612877065", "60.00", "2022-06-10 x"), NOW)).isNull();
        assertThat(s.accountPosts).containsOnlyKeys("T1");
        assertThat(s.calls).containsExactly("TRAN T1", "ACCT T1", "TRAN T1", "ACCT T1");
    }

    @Test
    void otherContentForAPostedTranIdConflicts() {
        FakeServices s = services();
        PostTranPosting p = new PostTranPosting(s);
        p.process(staged("T1", "4859452612877065", "60.00", "2022-06-10 x"), NOW);

        assertThatThrownBy(() -> p.process(staged("T1", "4859452612877065", "61.00", "2022-06-10 x"), NOW))
                .isInstanceOf(PostingConflictException.class);
        assertThat(s.accountPosts.get("T1")).isEqualByComparingTo("60.00");
    }

    @Test
    void theRejectRecordKeepsTheInputBytesAndAppendsTheTrailer() {
        byte[] raw = new byte[350];
        Arrays.fill(raw, (byte) 'x');
        byte[] r = PostTranPosting.rejectRecord(raw, 102, "OVERLIMIT TRANSACTION", CodePage.ASCII);

        assertThat(r).hasSize(430);
        assertThat(Arrays.copyOf(r, 350)).isEqualTo(raw);
        assertThat(new String(r, 350, 80, StandardCharsets.US_ASCII))
                .isEqualTo(String.format("%-80s", "0102OVERLIMIT TRANSACTION"));
    }

    @Test
    void theSummaryCountsEveryRecordAndTheRejects() {
        assertThat(PostTranPosting.summary(5, 2)).containsExactly("TRANSACTIONS PROCESSED :000000005",
                "TRANSACTIONS REJECTED  :000000002");
    }
}
