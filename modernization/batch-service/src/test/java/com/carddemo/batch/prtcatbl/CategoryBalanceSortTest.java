package com.carddemo.batch.prtcatbl;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.cobol.CodePage;
import java.nio.charset.StandardCharsets;
import java.util.List;
import org.junit.jupiter.api.Test;

/** PRTCATBL STEP10R SORT + OUTREC, written straight from the JCL control statements. */
class CategoryBalanceSortTest {

    private static byte[] balance(String acct, String type, String cat, String bal) {
        return String.format("%-50s", acct + type + cat + bal).getBytes(StandardCharsets.ISO_8859_1);
    }

    private static List<String> sorted(byte[]... records) {
        return CategoryBalanceSort.sort(List.of(records), CodePage.ASCII).stream()
                .map(r -> new String(r, StandardCharsets.ISO_8859_1)).toList();
    }

    @Test
    void sortsByAccountTypeAndCategoryAndEditsTheBalanceInto40Bytes() {
        List<String> out = sorted(
                balance("00000000010", "01", "0001", "0000001234M"),
                balance("00000000002", "02", "0001", "0000000050{"),
                balance("00000000002", "01", "0002", "0000000050{"),
                balance("00000000002", "01", "0001", "0000000000{"));

        assertThat(out).containsExactly(
                "00000000002 01 0001 000000000.00        ",
                "00000000002 01 0002 000000005.00        ",
                "00000000002 02 0001 000000005.00        ",
                "00000000010 01 0001 000000123.44        ");
        assertThat(out).allSatisfy(r -> assertThat(r).as("41-byte OUTREC into LRECL 40").hasSize(40));
    }

    @Test
    void zonedKeysSortByValueAndEqualKeysKeepInputOrder() {
        List<String> out = sorted(
                balance("00000000002", "01", "0001", "0000000001A"),
                balance("00000000002", "01", "0001", "0000000002B"),
                balance("00000000001", "01", "0001", "0000000003C"));

        assertThat(out).extracting(r -> r.substring(20, 32))
                .containsExactly("000000000.33", "000000000.11", "000000000.22");
    }
}
