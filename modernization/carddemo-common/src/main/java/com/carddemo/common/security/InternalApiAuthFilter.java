package com.carddemo.common.security;

import com.carddemo.common.error.CarddemoExceptionHandler;
import com.carddemo.common.error.CicsResp;
import com.carddemo.common.error.ErrorEnvelope;
import com.carddemo.common.traceability.NoCobolSource;
import com.nimbusds.jwt.JWTParser;
import jakarta.servlet.FilterChain;
import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import java.io.IOException;
import java.text.ParseException;
import java.util.List;
import java.util.Locale;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.web.filter.OncePerRequestFilter;
import org.springframework.web.util.UrlPathHelper;
import tools.jackson.databind.json.JsonMapper;

/**
 * The one filter on {@code /internal/v1/**} in every service (ADR-0008 / architecture §10): a missing, invalid, expired
 * or wrong-audience service token gets 401 in the common {@link ErrorEnvelope}. Outside {@code /internal/v1/**} a service
 * token is refused, so service tokens and end-user JWTs never stand in for each other.
 */
@NoCobolSource(reason = "ADR-0008 / architecture §10: service token filter on /internal/v1/**")
public class InternalApiAuthFilter extends OncePerRequestFilter {

    private static final Logger log = LoggerFactory.getLogger(InternalApiAuthFilter.class);
    private static final UrlPathHelper PATHS = new UrlPathHelper();

    private final ServiceTokenVerifier verifier;
    private final JsonMapper json;

    public InternalApiAuthFilter(ServiceTokenVerifier verifier, JsonMapper json) {
        this.verifier = verifier;
        this.json = json;
    }

    @Override
    protected void doFilterInternal(HttpServletRequest request, HttpServletResponse response, FilterChain chain)
            throws ServletException, IOException {
        String bearer = bearer(request);
        if (ServiceTokens.isInternalPath(normalizedPath(request))) {
            if (bearer == null) {
                unauthorized(response, "Service token required");
                return;
            }
            try {
                ServicePrincipal caller = verifier.verify(bearer);
                request.setAttribute(ServicePrincipal.REQUEST_ATTRIBUTE, caller);
                log.info("Internal call {} {} from {} as {}{}", request.getMethod(), printable(request.getRequestURI()),
                        caller.clientId(), caller.identity(), caller.jobExecutionId() == null ? ""
                                : " job=" + caller.jobName() + " jobExecutionId=" + caller.jobExecutionId());
            } catch (ServiceTokenException e) {
                log.warn("Rejected service token on {} {}: {}", request.getMethod(), printable(request.getRequestURI()),
                        printable(e.getCause() != null ? e.getCause().getMessage() : e.getMessage()));
                unauthorized(response, e.getMessage());
                return;
            }
        } else if (bearer != null && isServiceToken(bearer)) {
            unauthorized(response, "Service tokens are only accepted on /internal/v1");
            return;
        }
        chain.doFilter(request, response);
    }

    /** Decoded, without {@code ;} parameters, repeated slashes collapsed and lower-cased: no way around the prefix. */
    static String normalizedPath(HttpServletRequest request) {
        String path = PATHS.getPathWithinApplication(request).replaceAll("/{2,}", "/");
        return path.toLowerCase(Locale.ROOT);
    }

    private static String bearer(HttpServletRequest request) {
        String header = request.getHeader(HttpHeaders.AUTHORIZATION);
        if (header == null || !header.regionMatches(true, 0, "Bearer ", 0, 7)) {
            return null;
        }
        String token = header.substring(7).trim();
        return token.isEmpty() ? null : token;
    }

    private static boolean isServiceToken(String token) {
        try {
            var type = JWTParser.parse(token).getHeader().getType();
            return type != null && ServiceTokens.TYPE.equals(type.getType());
        } catch (ParseException | RuntimeException e) {
            return false;
        }
    }

    void unauthorized(HttpServletResponse response, String message) throws IOException {
        write(json, response, HttpStatus.UNAUTHORIZED, message);
    }

    static void write(JsonMapper json, HttpServletResponse response, HttpStatus status, String message)
            throws IOException {
        response.setStatus(status.value());
        if (status == HttpStatus.UNAUTHORIZED) {
            response.setHeader(HttpHeaders.WWW_AUTHENTICATE, "Bearer error=\"invalid_token\"");
        }
        response.setContentType(MediaType.APPLICATION_JSON_VALUE);
        ErrorEnvelope envelope = new ErrorEnvelope(status.value(), CicsResp.NOTAUTH.name(), message, null, null,
                List.of(), CarddemoExceptionHandler.traceId());
        json.writeValue(response.getOutputStream(), envelope);
    }

    /** Caller-supplied text (token header fields, paths) cannot start a forged log line. */
    /** Control characters replaced; 11-19 digit runs (account and card numbers) masked per architecture §7. */
    static String printable(String text) {
        return text == null ? null
                : text.replaceAll("\\p{Cntrl}", "?").replaceAll("(?<!\\d)\\d{11,19}(?!\\d)", "****");
    }
}
