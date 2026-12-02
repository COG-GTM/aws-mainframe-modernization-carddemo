package com.carddemo.batch.cbtrn01c;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.record.LineSequentialFile;
import com.carddemo.common.testsupport.CarddemoPaths;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.List;
import org.junit.jupiter.api.Test;

/** CBTRN01C SYSOUT; line parity with GnuCOBOL is proven by the golden set (verification GoldenSetIT). */
class DailyTranValidationTest {

    private static List<byte[]> sample(String file, int lrecl) throws Exception {
        byte[] data = Files.readAllBytes(CarddemoPaths.find("app/data/ASCII/" + file));
        return LineSequentialFile.read(data, lrecl).stream().map(LineSequentialFile.Line::record).toList();
    }

    @Test
    void displaysEachRecordAndItsLookups() throws Exception {
        byte[] valid = sample("dailytran.txt", DailyTranValidation.DALYTRAN_LENGTH).get(0);
        byte[] unknownCard = valid.clone();
        System.arraycopy("9999999999999999".getBytes(StandardCharsets.ISO_8859_1), 0, unknownCard, 262, 16);
        List<byte[]> xref = sample("cardxref.txt", DailyTranValidation.XREF_LENGTH);
        List<byte[]> accounts = sample("acctdata.txt", DailyTranValidation.ACCOUNT_LENGTH);

        List<String> sysout = new DailyTranValidation(CodePage.ASCII, xref, accounts).run(List.of(valid, unknownCard));

        String validText = new String(valid, StandardCharsets.ISO_8859_1);
        assertThat(sysout).startsWith("START OF EXECUTION OF PROGRAM CBTRN01C", validText, "SUCCESSFUL READ OF XREF",
                "CARD NUMBER: 4859452612877065", "ACCOUNT ID : 00000000007", "CUSTOMER ID: 000000007",
                "SUCCESSFUL READ OF ACCOUNT FILE").contains("INVALID CARD NUMBER FOR XREF")
                .anyMatch(l -> l.startsWith("CARD NUMBER 9999999999999999 COULD NOT BE VERIFIED. SKIPPING"))
                .endsWith("END OF EXECUTION OF PROGRAM CBTRN01C");
    }
}
