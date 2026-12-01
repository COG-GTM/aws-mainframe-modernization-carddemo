package com.aws.carddemo.exception;

import org.springframework.http.HttpStatus;

/** Business error carrying the original screen message (WS-MESSAGE / ERRMSGO) and an HTTP status. */
public class CardDemoException extends RuntimeException {

    private final HttpStatus status;

    public CardDemoException(HttpStatus status, String message) {
        super(message);
        this.status = status;
    }

    public HttpStatus getStatus() {
        return status;
    }

    /** CICS RESP NOTFND (13). */
    public static CardDemoException notFound(String message) {
        return new CardDemoException(HttpStatus.NOT_FOUND, message);
    }

    /** Field edit failure (WS-ERR-FLG = 'Y'). */
    public static CardDemoException invalid(String message) {
        return new CardDemoException(HttpStatus.BAD_REQUEST, message);
    }

    /** CICS RESP DUPKEY/DUPREC. */
    public static CardDemoException duplicate(String message) {
        return new CardDemoException(HttpStatus.CONFLICT, message);
    }

    /** Re-display awaiting confirmation (e.g. 'Confirm to make a bill payment...'). */
    public static CardDemoException confirmationRequired(String message) {
        return new CardDemoException(HttpStatus.PRECONDITION_REQUIRED, message);
    }
}
