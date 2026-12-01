package com.aws.carddemo.exception;

import java.time.OffsetDateTime;
import java.util.Map;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;
import org.springframework.http.converter.HttpMessageNotReadableException;
import org.springframework.web.bind.MethodArgumentNotValidException;
import org.springframework.dao.DataIntegrityViolationException;
import org.springframework.web.bind.annotation.ExceptionHandler;
import org.springframework.web.bind.annotation.RestControllerAdvice;
import org.springframework.web.method.annotation.MethodArgumentTypeMismatchException;

@RestControllerAdvice
public class GlobalExceptionHandler {

    @ExceptionHandler(CardDemoException.class)
    public ResponseEntity<Map<String, Object>> handle(CardDemoException e) {
        return body(e.getStatus(), e.getMessage());
    }

    /** Duplicate key = VSAM DUPREC on WRITE (409); any other constraint, e.g. a value too long, is a 400. */
    @ExceptionHandler(DataIntegrityViolationException.class)
    public ResponseEntity<Map<String, Object>> handle(DataIntegrityViolationException e) {
        Throwable cause = e.getCause();
        if (cause instanceof jakarta.persistence.EntityExistsException
                || (cause instanceof org.hibernate.exception.ConstraintViolationException cv
                        && cv.getKind() == org.hibernate.exception.ConstraintViolationException.ConstraintKind.UNIQUE)) {
            return body(HttpStatus.CONFLICT, "Record already exists...");
        }
        return body(HttpStatus.BAD_REQUEST, "Invalid data: a value exceeds its field length or format");
    }

    @ExceptionHandler(MethodArgumentNotValidException.class)
    public ResponseEntity<Map<String, Object>> handle(MethodArgumentNotValidException e) {
        String msg = e.getBindingResult().getFieldErrors().stream().findFirst()
                .map(f -> f.getDefaultMessage()).orElse("Invalid request");
        return body(HttpStatus.BAD_REQUEST, msg);
    }

    @ExceptionHandler({HttpMessageNotReadableException.class, MethodArgumentTypeMismatchException.class})
    public ResponseEntity<Map<String, Object>> handleUnreadable(Exception e) {
        return body(HttpStatus.BAD_REQUEST, "Invalid request");
    }

    private static ResponseEntity<Map<String, Object>> body(HttpStatus status, String message) {
        return ResponseEntity.status(status).body(Map.of(
                "timestamp", OffsetDateTime.now().toString(),
                "status", status.value(),
                "message", message));
    }
}
