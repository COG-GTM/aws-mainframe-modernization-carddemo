package com.carddemo.common.cobol.date;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.cobol.date.Csutldtc.Feedback;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

class CobolDateUtilitiesTest {

    @Test
    void CSUTLDTC_A000_MAIN_validDateMessageLayout() {
        Csutldtc.Result result = Csutldtc.validate("2022-07-18", "YYYY-MM-DD");
        assertThat(result.isValid()).isTrue();
        assertThat(result.returnCode()).isZero();
        assertThat(result.message()).hasSize(80)
                .isEqualTo("0000Mesg Code: 0000 Date is valid   TstDate: \u0000\n2022-07- Mask used:YYYY-MM-DD    ");
        assertThat(result.severityCode()).isEqualTo("0000");
        assertThat(result.messageNumber()).isEqualTo("0000");
        assertThat(result.lilianDay()).isEqualTo(160_619);
        assertThat(Csutldtc.validate("2000-01-01", "YYYY-MM-DD").lilianDay()).isEqualTo(152_385);
        assertThat(Csutldtc.validate("1582-10-15", "YYYY-MM-DD").lilianDay()).isEqualTo(1);
    }

    @ParameterizedTest(name = "{0} / {1} -> {2}")
    @CsvSource(delimiter = '|', value = {
        "2023-02-28|YYYY-MM-DD|VALID",
        "2024-02-29|YYYY-MM-DD|VALID",
        "20240229|YYYYMMDD|VALID",
        "2024060|YYYYDDD|VALID",
        "2023-02-29|YYYY-MM-DD|BAD_DATE_VALUE",
        "2023-04-31|YYYY-MM-DD|BAD_DATE_VALUE",
        "2023-13-01|YYYY-MM-DD|INVALID_MONTH",
        "2023-00-10|YYYY-MM-DD|INVALID_MONTH",
        "2023-1A-01|YYYY-MM-DD|NON_NUMERIC_DATA",
        "2023/01/01|YYYY-MM-DD|NON_NUMERIC_DATA",
        "2023-01-0|YYYY-MM-DD|INSUFFICIENT_DATA",
        "'          '|YYYY-MM-DD|INSUFFICIENT_DATA",
        "1582-10-14|YYYY-MM-DD|UNSUPPORTED_RANGE",
        "0000-01-01|YYYY-MM-DD|UNSUPPORTED_RANGE",
        "0000-02-29|YYYY-MM-DD|UNSUPPORTED_RANGE",
        "0000060|YYYYDDD|UNSUPPORTED_RANGE",
        "1582-10-15|YYYY-MM-DD|VALID",
        "2023-01-01|YYYY-XX-DD|BAD_PIC_STRING",
        "2023-01-01|'          '|BAD_PIC_STRING"
    })
    void CSUTLDTC_A000_MAIN_ceedaysFeedback(String date, String format, Feedback expected) {
        assertThat(Csutldtc.validate(date, format).feedback()).isEqualTo(expected);
    }

    @Test
    void COTRN02C_VALIDATE_INPUT_DATA_FIELDS_accepts2513() {
        Csutldtc.Result early = Csutldtc.validate("1500-01-01", "YYYY-MM-DD");
        assertThat(early.message()).startsWith("0003Mesg Code: 2513 Unsupp. Range   TstDate: \u0000\n1500-01-");
        assertThat(early.returnCode()).isEqualTo(3);
        assertThat(early.acceptedByOnlineEdit()).isTrue();
        assertThat(Csutldtc.validate("2023-02-30", "YYYY-MM-DD").acceptedByOnlineEdit()).isFalse();
    }

    @Test
    void L34_shortOrLongInputDoesNotCrash() {
        assertThat(Csutldtc.validate("20230101", "YYYY-MM-DD").feedback()).isEqualTo(Feedback.INSUFFICIENT_DATA);
        assertThat(Csutldtc.validate("2023-01-01-EXTRA", "YYYY-MM-DD").feedback()).isEqualTo(Feedback.VALID);
        assertThat(Csutldtc.validate(null, null).message()).hasSize(80);
    }

    @Test
    void COBDATFT_type2ToYyyymmddKeepsUnwrittenBytes() {
        String rec = Cobdatft.record('2', "2023-07-18", '2', "XXXXXXXXXXXXXXXXXXXX");
        String out = Cobdatft.call(rec);
        assertThat(Cobdatft.outputDate(out)).isEqualTo("20230718XXXXXXXXXXXX");
        assertThat(Cobdatft.errorMessage(out)).isBlank();
        assertThat(out).hasSize(Cobdatft.RECORD_LENGTH);
    }

    @Test
    void COBDATFT_type1ToIsoDate() {
        String out = Cobdatft.call(Cobdatft.record('1', "20230718", '1', ""));
        assertThat(Cobdatft.outputDate(out)).isEqualTo("2023-07-18          ");
    }

    @Test
    void COBDATFT_invalidCombinationsSetTheErrorMessage() {
        for (String rec : new String[] {
            Cobdatft.record('1', "20230718", '2', "OUT"),
            Cobdatft.record('1', "2023-07-18", '1', "OUT"),
            Cobdatft.record('2', "2023-07-18", '1', "OUT"),
            Cobdatft.record('3', "2023-07-18", '2', "OUT")}) {
            String out = Cobdatft.call(rec);
            assertThat(Cobdatft.errorMessage(out)).isEqualTo("INVALID INPUT" + " ".repeat(25));
            assertThat(Cobdatft.outputDate(out)).isEqualTo("OUT" + " ".repeat(17));
        }
    }
}
