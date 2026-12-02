package com.carddemo.common.error;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.http.HttpStatus;

/** CICS RESP conditions and edit outcomes mapped to HTTP (architecture.md §9, ADR-0007). */
@CobolSource(program = "COSGN00C", paragraph = "READ-USER-SEC-FILE", note = "EVALUATE WS-RESP-CD: NORMAL / NOTFND / OTHER")
@CobolSource(program = "COUSR01C", paragraph = "WRITE-USER-SEC-FILE", note = "DFHRESP(DUPREC) / DFHRESP(DUPKEY)")
@CobolSource(program = "COACTUPC", paragraph = "9700-CHECK-CHANGE-IN-REC", note = "record changed between screens")
@CobolSource(program = "COTRN02C", paragraph = "VALIDATE-INPUT-DATA-FIELDS", note = "WS-ERR-FLG edit failure")
@CobolSource(program = "COACTUPC", paragraph = "ABEND-ROUTINE", note = "abend")
public enum CicsResp {
    NOTFND(HttpStatus.NOT_FOUND),
    DUPREC(HttpStatus.CONFLICT),
    CHANGED(HttpStatus.CONFLICT),
    VALIDATION(HttpStatus.BAD_REQUEST),
    SIGNON_FAILED(HttpStatus.UNAUTHORIZED),
    /** 403 when the role is not allowed; use {@link CicsRespException#notAuthenticated} for 401. */
    NOTAUTH(HttpStatus.FORBIDDEN),
    NOTOPEN(HttpStatus.SERVICE_UNAVAILABLE),
    IOERR(HttpStatus.INTERNAL_SERVER_ERROR),
    ABEND(HttpStatus.INTERNAL_SERVER_ERROR);

    private final HttpStatus status;

    CicsResp(HttpStatus status) {
        this.status = status;
    }

    public HttpStatus status() {
        return status;
    }
}
