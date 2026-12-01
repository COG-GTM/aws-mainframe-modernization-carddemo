package com.aws.carddemo.seed;

import static org.assertj.core.api.Assertions.assertThat;

import com.aws.carddemo.domain.Account;
import com.aws.carddemo.util.ZonedDecimal;
import java.math.BigDecimal;
import java.util.List;
import org.junit.jupiter.api.Test;
import org.springframework.core.io.FileSystemResource;

class CopybookParsersTest {

    @Test
    void zonedDecimalOverpunchSignIsDecoded() {
        assertThat(ZonedDecimal.parse("00000001940{", 2)).isEqualByComparingTo("194.00");
        assertThat(ZonedDecimal.parse("0000005047G", 2)).isEqualByComparingTo("504.77");
        assertThat(ZonedDecimal.parse("0000000150}", 2)).isEqualByComparingTo("-15.00");
        assertThat(ZonedDecimal.parse("0000000123R", 2)).isEqualByComparingTo("-12.39");
    }

    @Test
    void zonedDecimalRoundTrips() {
        BigDecimal v = new BigDecimal("-1234.56");
        assertThat(ZonedDecimal.parse(ZonedDecimal.format(v, 9, 2), 2)).isEqualByComparingTo(v);
    }

    @Test
    void accountLayoutFollowsCvact01y() {
        String rec = "00000000042N00000012345{00000020000{00000001000{2014-11-202025-05-202025-05-20"
                + "00000000100{00000000050}12345     GOLD      ";
        Account a = CopybookParsers.account(rec);
        assertThat(a.getAccountId()).isEqualTo(42L);
        assertThat(a.getActiveStatus()).isEqualTo("N");
        assertThat(a.getCurrentBalance()).isEqualByComparingTo("1234.50");
        assertThat(a.getCreditLimit()).isEqualByComparingTo("2000.00");
        assertThat(a.getExpirationDate()).isEqualTo("2025-05-20");
        assertThat(a.getCurrentCycleCredit()).isEqualByComparingTo("10.00");
        assertThat(a.getCurrentCycleDebit()).isEqualByComparingTo("-5.00");
        assertThat(a.getAddressZip()).isEqualTo("12345");
        assertThat(a.getGroupId()).isEqualTo("GOLD");
    }

    /** The EBCDIC (IBM-037) VSAM unloads decode to exactly the same records as the ASCII extracts. */
    @Test
    void ebcdicUnloadMatchesAsciiExtract() throws Exception {
        List<String> ascii = RecordFileReader.read(new FileSystemResource("../app/data/ASCII/acctdata.txt"),
                RecordFormat.ASCII, CopybookParsers.ACCOUNT_LEN);
        List<String> ebcdic = RecordFileReader.read(
                new FileSystemResource("../app/data/EBCDIC/AWS.M2.CARDDEMO.ACCTDATA.PS"),
                RecordFormat.EBCDIC, CopybookParsers.ACCOUNT_LEN);
        assertThat(ebcdic).hasSameSizeAs(ascii);
        for (int i = 0; i < ascii.size(); i++) {
            Account a = CopybookParsers.account(ascii.get(i));
            Account e = CopybookParsers.account(ebcdic.get(i));
            assertThat(e.getAccountId()).isEqualTo(a.getAccountId());
            assertThat(e.getCurrentBalance()).isEqualByComparingTo(a.getCurrentBalance());
            assertThat(e.getCreditLimit()).isEqualByComparingTo(a.getCreditLimit());
            assertThat(e.getExpirationDate()).isEqualTo(a.getExpirationDate());
        }
    }
}
