package com.carddemo.batch.intcalc.record;

import static com.carddemo.batch.intcalc.record.CobolFields.alnum;
import static com.carddemo.batch.intcalc.record.CobolFields.parseSigned;
import static com.carddemo.batch.intcalc.record.CobolFields.parseUnsigned;
import static com.carddemo.batch.intcalc.record.CobolFields.signed;
import static com.carddemo.batch.intcalc.record.CobolFields.unsigned;

import com.carddemo.batch.intcalc.domain.Account;
import com.carddemo.batch.intcalc.domain.CardXref;
import com.carddemo.batch.intcalc.domain.DisclosureGroup;
import com.carddemo.batch.intcalc.domain.DisclosureGroupKey;
import com.carddemo.batch.intcalc.domain.TranCatBalance;
import com.carddemo.batch.intcalc.domain.Transaction;

/** Fixed-length record layouts from copybooks CVTRA01Y, CVACT03Y, CVTRA02Y, CVACT01Y and CVTRA05Y. */
public final class RecordCodecs {

    public static final int TRAN_CAT_BAL_LENGTH = 50;
    public static final int CARD_XREF_LENGTH = 50;
    public static final int DIS_GROUP_LENGTH = 50;
    public static final int ACCOUNT_LENGTH = 300;
    public static final int TRAN_LENGTH = 350;

    private RecordCodecs() {
    }

    public static TranCatBalance parseTranCatBalance(String r) {
        return new TranCatBalance(
                parseUnsigned(r.substring(0, 11)),
                r.substring(11, 13),
                (int) parseUnsigned(r.substring(13, 17)),
                parseSigned(r.substring(17, 28), 2));
    }

    public static String formatTranCatBalance(TranCatBalance b) {
        return unsigned(b.acctId(), 11)
                + alnum(b.tranTypeCd(), 2)
                + unsigned(b.tranCatCd(), 4)
                + signed(b.balance(), 9, 2)
                + alnum("", 22);
    }

    public static CardXref parseCardXref(String r) {
        return new CardXref(
                r.substring(0, 16),
                parseUnsigned(r.substring(16, 25)),
                parseUnsigned(r.substring(25, 36)));
    }

    public static DisclosureGroup parseDisclosureGroup(String r) {
        DisclosureGroupKey key = new DisclosureGroupKey(
                r.substring(0, 10).stripTrailing(),
                r.substring(10, 12),
                (int) parseUnsigned(r.substring(12, 16)));
        return new DisclosureGroup(key, parseSigned(r.substring(16, 22), 2));
    }

    public static String formatDisclosureGroup(DisclosureGroup g) {
        return alnum(g.key().acctGroupId(), 10)
                + alnum(g.key().tranTypeCd(), 2)
                + unsigned(g.key().tranCatCd(), 4)
                + signed(g.intRate(), 4, 2)
                + alnum("", 28);
    }

    public static Account parseAccount(String r) {
        return new Account(
                parseUnsigned(r.substring(0, 11)),
                r.substring(11, 12),
                parseSigned(r.substring(12, 24), 2),
                parseSigned(r.substring(24, 36), 2),
                parseSigned(r.substring(36, 48), 2),
                r.substring(48, 58),
                r.substring(58, 68),
                r.substring(68, 78),
                parseSigned(r.substring(78, 90), 2),
                parseSigned(r.substring(90, 102), 2),
                r.substring(102, 112),
                r.substring(112, 122).stripTrailing(),
                r.substring(122, 300));
    }

    public static String formatAccount(Account a) {
        return unsigned(a.getAcctId(), 11)
                + alnum(a.getActiveStatus(), 1)
                + signed(a.getCurrBal(), 10, 2)
                + signed(a.getCreditLimit(), 10, 2)
                + signed(a.getCashCreditLimit(), 10, 2)
                + alnum(a.getOpenDate(), 10)
                + alnum(a.getExpirationDate(), 10)
                + alnum(a.getReissueDate(), 10)
                + signed(a.getCurrCycCredit(), 10, 2)
                + signed(a.getCurrCycDebit(), 10, 2)
                + alnum(a.getAddrZip(), 10)
                + alnum(a.getGroupId(), 10)
                + alnum(a.getFiller(), 178);
    }

    public static String formatTransaction(Transaction t) {
        return alnum(t.tranId(), 16)
                + alnum(t.tranTypeCd(), 2)
                + unsigned(t.tranCatCd(), 4)
                + alnum(t.source(), 10)
                + alnum(t.description(), 100)
                + signed(t.amount(), 9, 2)
                + unsigned(t.merchantId(), 9)
                + alnum(t.merchantName(), 50)
                + alnum(t.merchantCity(), 50)
                + alnum(t.merchantZip(), 10)
                + alnum(t.cardNum(), 16)
                + alnum(t.origTs(), 26)
                + alnum(t.procTs(), 26)
                + alnum("", 20);
    }

    public static Transaction parseTransaction(String r) {
        return new Transaction(
                r.substring(0, 16),
                r.substring(16, 18),
                (int) parseUnsigned(r.substring(18, 22)),
                r.substring(22, 32).stripTrailing(),
                r.substring(32, 132).stripTrailing(),
                parseSigned(r.substring(132, 143), 2),
                parseUnsigned(r.substring(143, 152)),
                r.substring(152, 202).stripTrailing(),
                r.substring(202, 252).stripTrailing(),
                r.substring(252, 262).stripTrailing(),
                r.substring(262, 278),
                r.substring(278, 304),
                r.substring(304, 330));
    }
}
