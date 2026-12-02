package com.carddemo.common.cobol;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.Locale;
import org.junit.jupiter.api.Test;

class CobolValuesTest {

    @Test
    void CBACT04C_1300_COMPUTE_INTEREST_truncatesInsteadOfRounding() {
        // L1: 1234.56 x 12.00 / 1200 = 12.3456 -> 12.34 (HALF_UP would give 12.35)
        BigDecimal raw = new BigDecimal("1234.56").multiply(new BigDecimal("12.00"))
                .divide(new BigDecimal("1200"), 10, RoundingMode.DOWN);
        assertThat(CobolDecimal.truncate(raw, 2)).isEqualByComparingTo("12.34");
        assertThat(CobolDecimal.truncate(new BigDecimal("-12.349"), 2)).isEqualByComparingTo("-12.34");
    }

    @Test
    void CBTRN02C_2800_UPDATE_ACCOUNT_REC_rejectsOverflowOfThePicture() {
        assertThat(CobolDecimal.store(new BigDecimal("9999999999.999"), 10, 2)).isEqualByComparingTo("9999999999.99");
        assertThatThrownBy(() -> CobolDecimal.store(new BigDecimal("10000000000.00"), 10, 2))
                .isInstanceOf(ArithmeticException.class);
    }

    @Test
    void CBTRN02C_1000_DALYTRAN_GET_NEXT_decodesOverpunchedZonedDecimal() {
        assertThat(ZonedDecimal.decode("0000005047{", 2)).isEqualByComparingTo("504.70");
        assertThat(ZonedDecimal.decode("0000005047J", 2)).isEqualByComparingTo("-504.71");
        assertThat(ZonedDecimal.decode("00000050471", 2)).isEqualByComparingTo("504.71");
        assertThatThrownBy(() -> ZonedDecimal.decode("00000 5047{", 2)).isInstanceOf(IllegalArgumentException.class);
    }

    @Test
    void zonedDecimalRoundTrips() {
        assertThat(ZonedDecimal.encode(new BigDecimal("-504.719"), 11, 2)).isEqualTo("0000005047J");
        assertThat(ZonedDecimal.encode(new BigDecimal("1940.00"), 12, 2)).isEqualTo("00000019400{");
        assertThat(ZonedDecimal.decode(ZonedDecimal.encode(new BigDecimal("-0.05"), 11, 2), 2))
                .isEqualByComparingTo("-0.05");
    }

    @Test
    void COACTUPC_1210_EDIT_ACCOUNT_keepsLeadingZerosAndRangeChecks() {
        assertThat(CobolNumericId.format(1, 11)).isEqualTo("00000000001");
        assertThat(CobolNumericId.parse("00000000001", 11)).isEqualTo(1L);
        assertThatThrownBy(() -> CobolNumericId.format(100_000_000_000L, 11)).isInstanceOf(IllegalArgumentException.class);
        assertThatThrownBy(() -> CobolNumericId.parse("000000000012", 11)).isInstanceOf(IllegalArgumentException.class);
        assertThatThrownBy(() -> CobolNumericId.parse("-1", 11)).isInstanceOf(IllegalArgumentException.class);
        assertThatThrownBy(() -> CobolNumericId.parse(" 1", 11)).isInstanceOf(IllegalArgumentException.class);
    }

    @Test
    void formattingIgnoresTheDefaultLocale() {
        Locale saved = Locale.getDefault(Locale.Category.FORMAT);
        try {
            Locale.setDefault(Locale.Category.FORMAT, Locale.forLanguageTag("th-TH-u-nu-thai"));
            assertThat(CobolNumericId.format(42, 11)).isEqualTo("00000000042");
            assertThat(ZonedDecimal.encode(new BigDecimal("-504.71"), 11, 2)).isEqualTo("0000005047J");
        } finally {
            Locale.setDefault(Locale.Category.FORMAT, saved);
        }
    }

    @Test
    void COCRDLIC_9500_FILTER_RECORDS_blankMeansNoValue() {
        assertThat(CobolText.trimToNull("          ")).isNull();
        assertThat(CobolText.trimToNull("\0\0\0")).isNull();
        assertThat(CobolText.trimToNull(" ADMIN01 ")).isEqualTo(" ADMIN01");
        assertThat(CobolText.fixedWidth("ABCDEFGHIJ", 8)).isEqualTo("ABCDEFGH");
        assertThat(CobolText.fixedWidth("AB", 4)).isEqualTo("AB  ");
    }
}
