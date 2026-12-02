package com.carddemo.common.security;

import com.carddemo.common.traceability.NoCobolSource;
import java.io.IOException;
import java.util.Optional;
import org.springframework.http.HttpRequest;
import org.springframework.http.HttpStatus;
import org.springframework.http.client.ClientHttpRequestExecution;
import org.springframework.http.client.ClientHttpRequestInterceptor;
import org.springframework.http.client.ClientHttpResponse;

/**
 * Adds the cached service token to an outgoing internal call and retries once with a fresh token after a 401
 * (ADR-0008 / architecture §10).
 */
@NoCobolSource(reason = "ADR-0008 / architecture §10: bearer service token on outgoing internal calls")
public class ServiceTokenInterceptor implements ClientHttpRequestInterceptor {

    private final ServiceTokenClient tokens;
    private final String audience;
    private final ServiceCallerIdentity identity;

    public ServiceTokenInterceptor(ServiceTokenClient tokens, String audience, ServiceCallerIdentity identity) {
        this.tokens = tokens;
        this.audience = audience;
        this.identity = identity;
    }

    @Override
    public ClientHttpResponse intercept(HttpRequest request, byte[] body, ClientHttpRequestExecution execution)
            throws IOException {
        Optional<ServiceCallerIdentity.BatchJob> job = identity.batchJob();
        request.getHeaders().setBearerAuth(tokens.token(audience, job));
        ClientHttpResponse response = execution.execute(request, body);
        if (response.getStatusCode().value() != HttpStatus.UNAUTHORIZED.value()) {
            return response;
        }
        response.close();
        tokens.invalidate(audience, job);
        request.getHeaders().setBearerAuth(tokens.token(audience, job));
        return execution.execute(request, body);
    }
}
