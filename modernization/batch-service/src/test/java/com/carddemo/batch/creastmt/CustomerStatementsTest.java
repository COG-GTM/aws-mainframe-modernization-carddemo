package com.carddemo.batch.creastmt;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.batch.framework.ReturnCode;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import org.junit.jupiter.api.Test;

/** CBSTM03A rules the sample data does not reach; byte parity on the samples is proven by GoldenSetIT (CREASTMT). */
class CustomerStatementsTest {

    private static final String CARD = "4000000000000001";

    private static String trnx(String card, int id) {
        return String.format("%-350s", card + "%016d".formatted(id));
    }

    @Test
    void abendsOnTheEleventhTransactionOfACard() {
        List<String> trnx = new ArrayList<>();
        for (int i = 0; i < CustomerStatements.MAX_TRANS + 1; i++) {
            trnx.add(trnx(CARD, i));
        }

        assertThatThrownBy(() -> CustomerStatements.loadTransactions(trnx))
                .isInstanceOfSatisfying(BatchAbendException.class, e -> {
                    assertThat(e.abendCode()).isEqualTo(ReturnCode.ABEND);
                    assertThat(e.paragraph()).isEqualTo("8500-READTRNX-READ");
                });
        assertThat(CustomerStatements.loadTransactions(trnx.subList(0, CustomerStatements.MAX_TRANS))).hasSize(1);
    }

    @Test
    void abendsOnTheFiftySecondCard() {
        List<String> trnx = new ArrayList<>();
        for (int i = 0; i < CustomerStatements.MAX_CARDS + 1; i++) {
            trnx.add(trnx("%016d".formatted(i), i));
        }

        assertThatThrownBy(() -> CustomerStatements.loadTransactions(trnx)).isInstanceOf(BatchAbendException.class)
                .hasMessageContaining("cards");
        assertThat(CustomerStatements.loadTransactions(trnx.subList(0, CustomerStatements.MAX_CARDS)))
                .hasSize(CustomerStatements.MAX_CARDS);
    }

    private static CustomerStatements htmlSpecials() {
        String customer = String.format("%-500s", "000000001" + "%-25s".formatted("A&B") + "%-25s".formatted("M")
                + "%-25s".formatted("<C>") + "&".repeat(50));
        String account = String.format("%-300s", "00000000001Y00000001940{");
        String xref = CARD + "000000001" + "00000000001";
        return new CustomerStatements().run(List.of(trnx("9999999999999999", 1)), List.of(xref),
                Map.of("000000001", customer), Map.of("00000000001", account));
    }

    @Test
    void escapesHtmlAndTruncatesOnWholeEntitiesKeepingTheClosingTag() {
        CustomerStatements out = htmlSpecials();

        assertThat(out.htmlStatements()).allSatisfy(l -> assertThat(l).hasSize(CustomerStatements.HTML_LRECL));
        assertThat(out.htmlStatements()).anySatisfy(l -> assertThat(l).contains("A&amp;B M &lt;C&gt;"));
        String address = out.htmlStatements().stream().filter(l -> l.contains("&amp;&amp;")).findFirst().orElseThrow();
        assertThat(address.stripTrailing()).endsWith("</p>").doesNotContainPattern("&(?!amp;|lt;|gt;)");
        assertThat(out.statements()).allSatisfy(l -> assertThat(l).hasSize(CustomerStatements.STMT_LRECL));
    }

    /**
     * Deviation L26 (prior-work-lessons 6): CBSTM03A writes {@code & < >} raw, Java escapes them, so this fixture
     * cannot match the COBOL reference. Its HTML is compared byte for byte with the reviewed expected output.
     */
    @Test
    void htmlSpecialsMatchTheReviewedL26ExpectedBytes() throws Exception {
        byte[] expected;
        try (var in = getClass().getResourceAsStream("L26-html-specials.expected.txt")) {
            expected = in.readAllBytes();
        }
        String actual = String.join("\n", htmlSpecials().htmlStatements()) + "\n";
        if (Boolean.getBoolean("l26.write")) {
            java.nio.file.Files.writeString(java.nio.file.Path.of("target/L26-html-specials.actual.txt"), actual,
                    java.nio.charset.StandardCharsets.ISO_8859_1);
        }

        assertThat(actual.getBytes(java.nio.charset.StandardCharsets.ISO_8859_1)).isEqualTo(expected);
    }

    @Test
    void editsAmountsLikeTheStatementPictures() {
        assertThat(CustomerStatements.edit(new BigDecimal("-47.88"), true)).isEqualTo("       47.88-");
        assertThat(CustomerStatements.edit(new BigDecimal("492.00"), false)).isEqualTo("000000492.00 ");
        assertThat(CustomerStatements.edit(BigDecimal.ZERO.setScale(2), true)).isEqualTo("         .00 ");
    }
}
