package com.carddemo.common.error;

import com.carddemo.common.traceability.CobolSource;
import java.util.HexFormat;
import java.util.List;
import java.util.concurrent.ThreadLocalRandom;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.slf4j.MDC;
import java.sql.SQLException;
import org.springframework.dao.DataIntegrityViolationException;
import org.springframework.dao.DuplicateKeyException;
import org.springframework.dao.OptimisticLockingFailureException;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.HttpStatusCode;
import org.springframework.http.MediaType;
import org.springframework.http.ProblemDetail;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.MethodArgumentNotValidException;
import org.springframework.web.bind.annotation.ExceptionHandler;
import org.springframework.web.bind.annotation.RestControllerAdvice;
import org.springframework.web.context.request.WebRequest;
import org.springframework.web.servlet.mvc.method.annotation.ResponseEntityExceptionHandler;

/** One advice for every service: RESP conditions, edits, version conflicts and abends → {@link ErrorEnvelope}. */
@RestControllerAdvice
@CobolSource(program = "COACTUPC", paragraph = "ABEND-ROUTINE", note = "unhandled condition → logged 500 ABEND")
public class CarddemoExceptionHandler extends ResponseEntityExceptionHandler {

    static final String CHANGED_MESSAGE = "Record changed by some one else. Please review";

    private static final Logger log = LoggerFactory.getLogger(CarddemoExceptionHandler.class);

    @ExceptionHandler(CicsRespException.class)
    public ResponseEntity<ErrorEnvelope> cicsResp(CicsRespException ex) {
        return respond(ex.status(), ex.resp().name(), ex.getMessage(), ex.program(), ex.paragraph(), ex.fieldErrors(), ex);
    }

    @Override
    protected ResponseEntity<Object> handleMethodArgumentNotValid(MethodArgumentNotValidException ex, HttpHeaders headers,
                                                                  HttpStatusCode status, WebRequest request) {
        List<FieldError> errors = ex.getBindingResult().getFieldErrors().stream()
                .map(e -> new FieldError(e.getField(), e.getDefaultMessage()))
                .toList();
        String message = errors.isEmpty() ? "Invalid request" : errors.getFirst().message();
        return widen(respond(HttpStatus.BAD_REQUEST, CicsResp.VALIDATION.name(), message, null, null, errors, ex));
    }

    @ExceptionHandler(OptimisticLockingFailureException.class)
    @CobolSource(program = "COACTUPC", paragraph = "9700-CHECK-CHANGE-IN-REC")
    public ResponseEntity<ErrorEnvelope> changed(OptimisticLockingFailureException ex) {
        return respond(HttpStatus.CONFLICT, CicsResp.CHANGED.name(), CHANGED_MESSAGE, null, null, List.of(), ex);
    }

    /**
     * JDBC translation raises {@link DuplicateKeyException}; JPA/Hibernate translation raises a plain
     * {@link DataIntegrityViolationException}, so a unique violation is also recognised by SQLSTATE 23505.
     * Any other integrity violation is an abend, as an unexpected RESP would be.
     */
    @ExceptionHandler(DataIntegrityViolationException.class)
    @CobolSource(program = "COUSR01C", paragraph = "WRITE-USER-SEC-FILE", note = "DFHRESP(DUPREC) / DFHRESP(DUPKEY)")
    public ResponseEntity<ErrorEnvelope> integrityViolation(DataIntegrityViolationException ex) {
        if (ex instanceof DuplicateKeyException || isUniqueViolation(ex)) {
            return respond(HttpStatus.CONFLICT, CicsResp.DUPREC.name(), "Record already exists", null, null, List.of(), ex);
        }
        return abend(ex);
    }

    /** Spring MVC's own errors (unknown path, unreadable body, wrong method) keep their status. */
    @Override
    protected ResponseEntity<Object> handleExceptionInternal(Exception ex, Object body, HttpHeaders headers,
                                                             HttpStatusCode status, WebRequest request) {
        String code = status.value() == 404 ? CicsResp.NOTFND.name()
                : status.is4xxClientError() ? CicsResp.VALIDATION.name() : CicsResp.IOERR.name();
        String message = body instanceof ProblemDetail problem && problem.getDetail() != null
                ? problem.getDetail() : HttpStatus.valueOf(status.value()).getReasonPhrase();
        return widen(respond(status, headers, code, message, null, null, List.of(), ex));
    }

    @ExceptionHandler(Exception.class)
    public ResponseEntity<ErrorEnvelope> abend(Exception ex) {
        return respond(HttpStatus.INTERNAL_SERVER_ERROR, CicsResp.ABEND.name(), "Unexpected error", null, null,
                List.of(), ex);
    }

    private static boolean isUniqueViolation(Throwable ex) {
        for (Throwable t = ex; t != null; t = t.getCause()) {
            if (t instanceof SQLException sql && "23505".equals(sql.getSQLState())) {
                return true;
            }
        }
        return false;
    }

    private ResponseEntity<ErrorEnvelope> respond(HttpStatusCode status, String code, String message, String program,
                                                  String paragraph, List<FieldError> fieldErrors, Exception ex) {
        return respond(status, HttpHeaders.EMPTY, code, message, program, paragraph, fieldErrors, ex);
    }

    /** {@code headers} keeps what Spring MVC set on its own errors, e.g. {@code Allow} on 405, {@code Accept} on 415. */
    private ResponseEntity<ErrorEnvelope> respond(HttpStatusCode status, HttpHeaders headers, String code, String message,
                                                  String program, String paragraph, List<FieldError> fieldErrors,
                                                  Exception ex) {
        String traceId = traceId();
        if (status.is5xxServerError()) {
            log.error("{} {} program={} paragraph={} traceId={}", status.value(), code, program, paragraph, traceId, ex);
        }
        // Explicit JSON: the envelope is returned even when the client only accepts text/html.
        return ResponseEntity.status(status)
                .headers(headers)
                .contentType(MediaType.APPLICATION_JSON)
                .body(new ErrorEnvelope(status.value(), code, message, program, paragraph, fieldErrors, traceId));
    }

    @SuppressWarnings({"unchecked", "rawtypes"})
    private static ResponseEntity<Object> widen(ResponseEntity<ErrorEnvelope> response) {
        return (ResponseEntity) response;
    }

    /** The MDC {@code traceId}, or a fresh 32-hex id; shared with filters that write the envelope themselves. */
    public static String traceId() {
        String fromMdc = MDC.get("traceId");
        if (fromMdc != null && !fromMdc.isBlank()) {
            return fromMdc;
        }
        byte[] id = new byte[16];
        ThreadLocalRandom.current().nextBytes(id);
        return HexFormat.of().formatHex(id);
    }
}
