package com.carddemo.batch.intcalc.job;

/** Equivalent of 9999-ABEND-PROGRAM: CALL 'CEE3ABD' USING ABCODE (999). */
public class BatchAbendException extends RuntimeException {

    public static final int ABEND_CODE = 999;

    private final String fileStatus;

    public BatchAbendException(String message, String fileStatus, Throwable cause) {
        super(message + " (FILE STATUS " + fileStatus + ", ABEND U" + ABEND_CODE + ")", cause);
        this.fileStatus = fileStatus;
    }

    public String getFileStatus() {
        return fileStatus;
    }

    public int getAbendCode() {
        return ABEND_CODE;
    }
}
