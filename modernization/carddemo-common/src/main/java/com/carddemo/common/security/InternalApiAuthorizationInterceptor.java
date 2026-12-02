package com.carddemo.common.security;

import com.carddemo.common.traceability.NoCobolSource;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import java.util.Arrays;
import org.springframework.core.annotation.AnnotatedElementUtils;
import org.springframework.http.HttpStatus;
import org.springframework.web.method.HandlerMethod;
import org.springframework.web.servlet.HandlerInterceptor;
import tools.jackson.databind.json.JsonMapper;

/**
 * Second line behind {@link InternalApiAuthFilter} (ADR-0008 / architecture §10): an {@link InternalApi} handler is never
 * entered without a verified service token, and a caller identity not in {@link InternalApi#callers()} gets 403.
 */
@NoCobolSource(reason = "ADR-0008 / architecture §10: caller identity check on internal handlers")
public class InternalApiAuthorizationInterceptor implements HandlerInterceptor {

    private final JsonMapper json;

    public InternalApiAuthorizationInterceptor(JsonMapper json) {
        this.json = json;
    }

    @Override
    public boolean preHandle(HttpServletRequest request, HttpServletResponse response, Object handler)
            throws Exception {
        if (!(handler instanceof HandlerMethod method)) {
            return true;
        }
        InternalApi api = internalApi(method);
        boolean internalPath = ServiceTokens.isInternalPath(InternalApiAuthFilter.normalizedPath(request));
        if (api == null && !internalPath) {
            return true;
        }
        if (!(request.getAttribute(ServicePrincipal.REQUEST_ATTRIBUTE) instanceof ServicePrincipal principal)) {
            InternalApiAuthFilter.write(json, response, HttpStatus.UNAUTHORIZED, "Service token required");
            return false;
        }
        if (api == null || !Arrays.asList(api.callers()).contains(principal.identity())) {
            InternalApiAuthFilter.write(json, response, HttpStatus.FORBIDDEN,
                    "Caller " + principal.identity() + " is not allowed");
            return false;
        }
        return true;
    }

    public static InternalApi internalApi(HandlerMethod method) {
        InternalApi onMethod = AnnotatedElementUtils.findMergedAnnotation(method.getMethod(), InternalApi.class);
        return onMethod != null ? onMethod
                : AnnotatedElementUtils.findMergedAnnotation(method.getBeanType(), InternalApi.class);
    }
}
