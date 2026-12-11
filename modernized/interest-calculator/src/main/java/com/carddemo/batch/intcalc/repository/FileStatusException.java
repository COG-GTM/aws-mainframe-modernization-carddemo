package com.carddemo.batch.intcalc.repository;

/** An I/O outcome the program cannot continue from, carrying the equivalent 2-byte COBOL file status. */
public class FileStatusException extends RuntimeException {

    private final String fileStatus;

    public FileStatusException(String fileStatus, String message) {
        this(fileStatus, message, null);
    }

    public FileStatusException(String fileStatus, String message, Throwable cause) {
        super(message, cause);
        this.fileStatus = fileStatus;
    }

    public String getFileStatus() {
        return fileStatus;
    }
}
