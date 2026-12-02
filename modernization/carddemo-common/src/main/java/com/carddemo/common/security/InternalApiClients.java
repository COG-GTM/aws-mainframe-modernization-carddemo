package com.carddemo.common.security;

import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.web.client.RestClient;

/**
 * The shared client for calling another service's {@code /internal/v1/**} (ADR-0008 / architecture §10): every request
 * carries a cached service token for {@code audience}, refreshed before expiry.
 */
@NoCobolSource(reason = "ADR-0008 / architecture §10: shared internal API client")
public class InternalApiClients {

    private final ServiceTokenClient tokens;
    private final ServiceCallerIdentity identity;

    public InternalApiClients(ServiceTokenClient tokens, ServiceCallerIdentity identity) {
        this.tokens = tokens;
        this.identity = identity;
    }

    /** A client for {@code baseUrl}, the service whose client id (audience) is {@code audience}. */
    public RestClient forService(String baseUrl, String audience) {
        if (!ServiceTokens.SERVICES.contains(audience)) {
            throw new IllegalArgumentException("Unknown service audience " + audience);
        }
        return RestClient.builder()
                .baseUrl(baseUrl)
                .requestInterceptor(new ServiceTokenInterceptor(tokens, audience, identity))
                .build();
    }
}
