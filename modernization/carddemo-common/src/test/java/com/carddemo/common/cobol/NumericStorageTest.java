package com.carddemo.common.cobol;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import java.math.BigDecimal;
import java.util.HexFormat;
import org.junit.jupiter.api.Test;

/** L1, L2, L5: COMP-3 / COMP layout, ROUNDED versus truncation, and high-order truncation on MOVE. */
class NumericStorageTest {

    private static byte[] hex(String hex) {
        return HexFormat.of().parseHex(hex);
    }

    @Test
    void packedDecimalSignsAndLength() {
        assertThat(PackedDecimal.length(12)).isEqualTo(7);
        assertThat(PackedDecimal.length(3)).isEqualTo(2);
        assertThat(PackedDecimal.decode(hex("0000000123456c"), 0, 12, 2, true)).isEqualTo(new BigDecimal("1234.56"));
        assertThat(PackedDecimal.decode(hex("0000000123456d"), 0, 12, 2, true)).isEqualTo(new BigDecimal("-1234.56"));
        assertThat(PackedDecimal.decode(hex("0000000123456f"), 0, 12, 2, true)).isEqualTo(new BigDecimal("1234.56"));
        assertThat(PackedDecimal.decode(hex("750f"), 0, 3, 0, false)).isEqualTo(new BigDecimal("750"));
        byte[] out = new byte[7];
        PackedDecimal.encode(new BigDecimal("-1234.567"), 12, 2, true, out, 0);
        assertThat(HexFormat.of().formatHex(out)).isEqualTo("0000000123456d");
        PackedDecimal.encode(new BigDecimal("1234.56"), 12, 2, false, out, 0);
        assertThat(HexFormat.of().formatHex(out)).isEqualTo("0000000123456f");
    }

    @Test
    void packedDecimalRejectsInvalidContent() {
        assertThatThrownBy(() -> PackedDecimal.decode(hex("123c"), 0, 2, 0, true))
                .hasMessageContaining("more digits");
        assertThatThrownBy(() -> PackedDecimal.decode(hex("750d"), 0, 3, 0, false))
                .hasMessageContaining("unsigned");
        assertThatThrownBy(() -> PackedDecimal.decode(hex("7a0c"), 0, 3, 0, true))
                .hasMessageContaining("digit");
        assertThatThrownBy(() -> PackedDecimal.decode(hex("7501"), 0, 3, 0, true))
                .hasMessageContaining("sign");
    }

    @Test
    void binaryWidthsAndPictureDigits() {
        assertThat(BinaryNumber.length(4)).isEqualTo(2);
        assertThat(BinaryNumber.length(9)).isEqualTo(4);
        assertThat(BinaryNumber.length(18)).isEqualTo(8);
        assertThat(BinaryNumber.decode(hex("fffffffffffffc18"), 0, 12, 2, true)).isEqualTo(new BigDecimal("-10.00"));
        assertThat(BinaryNumber.decode(hex("03e7"), 0, 3, 0, false)).isEqualTo(new BigDecimal("999"));
        assertThatThrownBy(() -> BinaryNumber.decode(hex("03e8"), 0, 3, 0, false))
                .hasMessageContaining("more digits than PIC 9(3)");
        assertThatThrownBy(() -> BinaryNumber.decode(hex("8000000000000000"), 0, 12, 2, true))
                .hasMessageContaining("more digits");
        byte[] out = new byte[8];
        BinaryNumber.encode(new BigDecimal("-10.009"), 12, 2, true, out, 0);
        assertThat(HexFormat.of().formatHex(out)).isEqualTo("fffffffffffffc18");
        assertThatThrownBy(() -> BinaryNumber.encode(new BigDecimal("-1"), 9, 0, false, new byte[4], 0))
                .isInstanceOf(IllegalArgumentException.class);
    }

    @Test
    void unsignedZonedFieldsArePlainDigits() {
        assertThat(ZonedDecimal.decode("00000000001", 0, false)).isEqualTo(BigDecimal.ONE);
        assertThat(ZonedDecimal.encode(new BigDecimal("42"), 4, 0, false)).isEqualTo("0042");
        assertThatThrownBy(() -> ZonedDecimal.decode("0000000000A", 0, false)).isInstanceOf(IllegalArgumentException.class);
    }

    @Test
    void roundedVersusTruncated() {
        Picture amount = Picture.parse("S9(09)V99");
        BigDecimal raw = new BigDecimal("12.345");
        assertThat(CobolDecimal.compute(raw, amount, false)).isEqualTo(new BigDecimal("12.34"));
        assertThat(CobolDecimal.compute(raw, amount, true)).isEqualTo(new BigDecimal("12.35"));
        assertThat(CobolDecimal.compute(raw.negate(), amount, true)).isEqualTo(new BigDecimal("-12.35"));
        assertThat(CobolDecimal.compute(new BigDecimal("-12.344"), amount, true)).isEqualTo(new BigDecimal("-12.34"));
    }

    @Test
    void COBIL00C_PROCESS_ENTER_KEY_moveDropsHighOrderDigits() {
        Picture tranAmt = Picture.parse("S9(09)V99");
        assertThat(CobolDecimal.move(new BigDecimal("1234567890.12"), tranAmt)).isEqualTo(new BigDecimal("234567890.12"));
        assertThat(CobolDecimal.move(new BigDecimal("-1234567890.129"), tranAmt)).isEqualTo(new BigDecimal("-234567890.12"));
        assertThat(CobolDecimal.move(new BigDecimal("-5.5"), Picture.parse("9(3)"))).isEqualTo(new BigDecimal("5"));
        assertThat(CobolDecimal.compute(new BigDecimal("999.995"), Picture.parse("9(3)V99"), true))
                .isEqualTo(new BigDecimal("0.00"));
        assertThatThrownBy(() -> CobolDecimal.move(BigDecimal.ONE, Picture.parse("X(3)")))
                .isInstanceOf(IllegalArgumentException.class);
    }
}
