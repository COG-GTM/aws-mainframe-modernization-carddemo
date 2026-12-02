package com.carddemo.batch.utility;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.common.traceability.CobolSource;
import java.nio.file.Path;
import java.util.List;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;

/**
 * The shape the three KSDS listing programs share: DISPLAY 'START OF EXECUTION OF PROGRAM x', open the KSDS INPUT,
 * READ ... INTO the record and DISPLAY it until status 10, close, DISPLAY 'END OF EXECUTION OF PROGRAM x'. The KSDS DD
 * is its unload (line sequential, the s3.4 / GnuCOBOL form), read in key order. A file that cannot be opened or read
 * DISPLAYs the program's error text and 'FILE STATUS IS: NNNN' and abends U999 (CEE3ABD ABCODE 999).
 *
 * @param program    COBOL program, e.g. CBACT02C
 * @param dd         KSDS DD, e.g. CARDFILE
 * @param lrecl      record length
 * @param keyLength  primary key length (offset 0)
 * @param openError  DISPLAY text of a failed OPEN
 * @param readError  DISPLAY text of a failed READ
 * @param abend      paragraph that calls CEE3ABD
 * @param displayOnRead the GET-NEXT paragraph also DISPLAYs each record it reads (CBACT03C, CBCUS01C; commented out
 *                   in CBACT02C), so every record is listed twice
 */
@CobolSource(program = "CBACT02C")
@CobolSource(program = "CBACT03C")
@CobolSource(program = "CBCUS01C")
public record KsdsListing(String program, String dd, int lrecl, int keyLength, String openError, String readError,
                          String abend, String openParagraph, String readParagraph, boolean displayOnRead) {

    static final String OPEN_STATUS = "0035";
    static final String READ_STATUS = "0030";

    @CobolSource(program = "CBACT02C", paragraph = "1000-CARDFILE-GET-NEXT")
    @CobolSource(program = "CBACT03C", paragraph = "1000-XREFFILE-GET-NEXT")
    @CobolSource(program = "CBCUS01C", paragraph = "1000-CUSTFILE-GET-NEXT",
            note = "with 0000-*-OPEN, the main PERFORM UNTIL END-OF-FILE loop and 9000-*-CLOSE")
    public RepeatStatus execute(StepContribution contribution, DatasetResolver resolver) {
        StepExecution step = contribution.getStepExecution();
        Sysout sysout = new Sysout(program);
        try {
            sysout.display("START OF EXECUTION OF PROGRAM " + program);
            byte[] data;
            try {
                Path path = resolver.resolve(step, dd, null);
                data = JobFiles.read(dd, path);
            } catch (RuntimeException e) {
                throw abend(sysout, openError, OPEN_STATUS, openParagraph, e);
            }
            List<byte[]> records;
            try {
                records = KsdsImage.read(data, lrecl, keyLength);
            } catch (RuntimeException e) {
                throw abend(sysout, readError, READ_STATUS, readParagraph, e);
            }
            for (byte[] record : records) {
                if (displayOnRead) {
                    sysout.display(record);
                }
                sysout.display(record);
                contribution.incrementReadCount();
            }
            sysout.display("END OF EXECUTION OF PROGRAM " + program);
            return RepeatStatus.FINISHED;
        } finally {
            sysout.close(step);
        }
    }

    /** DISPLAY error text, 9910-DISPLAY-IO-STATUS ('FILE STATUS IS: NNNN' + status), then 9999 / Z-ABEND-PROGRAM. */
    private BatchAbendException abend(Sysout sysout, String error, String status, String paragraph, Exception e) {
        sysout.display(error);
        sysout.display("FILE STATUS IS: NNNN" + status);
        sysout.display("ABENDING PROGRAM");
        return new BatchAbendException(999, program, paragraph, e.getMessage(), e);
    }
}
