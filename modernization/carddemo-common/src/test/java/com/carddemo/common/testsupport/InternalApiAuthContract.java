package com.carddemo.common.testsupport;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.security.InternalApi;
import com.carddemo.common.security.InternalApiAuthorizationInterceptor;
import com.carddemo.common.security.ServiceTokens;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Set;
import java.util.stream.Stream;
import org.springframework.context.ApplicationContext;
import org.springframework.web.bind.annotation.RequestMethod;
import org.springframework.web.servlet.mvc.method.RequestMappingInfo;
import org.springframework.web.servlet.mvc.method.annotation.RequestMappingHandlerMapping;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

/**
 * {@code g-internal-auth} (ADR-0008 / architecture §10): every {@code /internal/v1/**} endpoint a running service maps,
 * plus an unmapped probe, rejects a missing, malformed, expired, foreign-key, wrong-audience, end-user and forged
 * {@code BATCH} token with 401 in the error envelope, answers a wrong caller identity with 403, and lets an allowed
 * caller through. A service token is refused on {@code /api/v1/**}.
 */
public final class InternalApiAuthContract {

    public static final String PROBE = "/internal/v1/g-internal-auth-probe";

    private static final HttpClient HTTP = HttpClient.newHttpClient();
    private static final JsonMapper JSON = JsonMapper.builder().build();

    /** A mapped internal endpoint and its allowed callers (empty when {@link InternalApi} is missing). */
    public record Endpoint(String method, String pattern, Set<String> callers) {
    }

    private InternalApiAuthContract() {
    }

    /** Every handler mapped under {@code /internal/v1}, from the running application's handler mappings. */
    public static List<Endpoint> internalEndpoints(ApplicationContext context) {
        List<Endpoint> endpoints = new ArrayList<>();
        context.getBeansOfType(RequestMappingHandlerMapping.class).values().forEach(mapping ->
                mapping.getHandlerMethods().forEach((info, handler) -> {
                    InternalApi api = InternalApiAuthorizationInterceptor.internalApi(handler);
                    Set<String> callers = api == null ? Set.of() : Set.of(api.callers());
                    for (String pattern : patterns(info)) {
                        if (ServiceTokens.isInternalPath(pattern)) {
                            for (String method : methods(info)) {
                                endpoints.add(new Endpoint(method, pattern, callers));
                            }
                        }
                    }
                }));
        return endpoints;
    }

    /** Runs the contract against {@code port}; returns one line per check for the test report. */
    public static List<String> assertEveryInternalEndpointRequiresAServiceToken(ApplicationContext context, int port,
                                                                              String audience) {
        List<String> report = new ArrayList<>();
        List<Endpoint> endpoints = internalEndpoints(context);
        for (Endpoint endpoint : endpoints) {
            assertThat(endpoint.callers())
                    .as("%s %s must declare @InternalApi(callers)", endpoint.method(), endpoint.pattern())
                    .isNotEmpty();
        }
        String other = ServiceTokens.SERVICES.stream().filter(s -> !s.equals(audience)).findFirst().orElseThrow();
        List<Endpoint> targets = new ArrayList<>(endpoints);
        targets.add(new Endpoint("GET", PROBE, Set.of()));
        for (Endpoint endpoint : targets) {
            String path = endpoint.pattern().replaceAll("\\{[^}]+}", "1").replace("/**", "/x");
            String caller = endpoint.callers().isEmpty() ? audience : endpoint.callers().iterator().next();
            rejected(report, port, endpoint, path, "missing", null);
            rejected(report, port, endpoint, path, "malformed", "not-a-jwt");
            rejected(report, port, endpoint, path, "expired", ServiceTokenFixture.expired(audience, caller));
            rejected(report, port, endpoint, path, "foreign-key", ServiceTokenFixture.foreignKey(audience, caller));
            rejected(report, port, endpoint, path, "wrong-audience", ServiceTokenFixture.valid(other, caller));
            rejected(report, port, endpoint, path, "end-user-jwt", ServiceTokenFixture.endUser(audience));
            rejected(report, port, endpoint, path, "forged-BATCH", ServiceTokenFixture.forgedBatch(audience));
            rejected(report, port, endpoint, path, "unnamed-BATCH-job", ServiceTokenFixture.unnamedBatchJob(audience));
            if (endpoint.callers().isEmpty()) {
                int status = send(port, endpoint.method(), path, ServiceTokenFixture.valid(audience, audience)).statusCode();
                assertThat(status).as("valid token on unmapped %s", path).isEqualTo(404);
                report.add(line(endpoint, "valid-token", status));
                continue;
            }
            // batch-service outside a job execution first: the identity L37 must keep away from BATCH-only endpoints.
            String wrongIdentity = Stream.concat(Stream.of(ServiceTokens.BATCH_CLIENT, ServiceTokens.BATCH),
                            ServiceTokens.SERVICES.stream())
                    .filter(id -> !endpoint.callers().contains(id)).findFirst().orElseThrow();
            HttpResponse<String> forbidden = send(port, endpoint.method(), path,
                    ServiceTokenFixture.valid(audience, wrongIdentity));
            assertEnvelope(forbidden, 403, endpoint + " wrong identity " + wrongIdentity);
            report.add(line(endpoint, "wrong-identity(" + wrongIdentity + ")", forbidden.statusCode()));
            int allowed = send(port, endpoint.method(), path, ServiceTokenFixture.valid(audience, caller)).statusCode();
            assertThat(allowed).as("%s with an allowed caller %s", endpoint, caller).isNotIn(401, 403);
            report.add(line(endpoint, "allowed(" + caller + ")", allowed));
        }
        HttpResponse<String> api = send(port, "GET", "/api/v1/g-internal-auth-probe",
                ServiceTokenFixture.valid(audience, audience));
        assertEnvelope(api, 401, "service token on /api/v1");
        report.add("GET /api/v1/** service-token -> " + api.statusCode());
        report.forEach(l -> System.out.println("g-internal-auth " + audience + ": " + l));
        return report;
    }

    private static void rejected(List<String> report, int port, Endpoint endpoint, String path, String kind,
                                 String token) {
        HttpResponse<String> response = send(port, endpoint.method(), path, token);
        assertEnvelope(response, 401, endpoint.method() + " " + path + " " + kind);
        report.add(line(endpoint, kind, response.statusCode()));
    }

    private static String line(Endpoint endpoint, String kind, int status) {
        return endpoint.method() + " " + endpoint.pattern() + " " + kind + " -> " + status;
    }

    public static void assertEnvelope(HttpResponse<String> response, int status, String what) {
        assertThat(response.statusCode()).as("%s: %s", what, response.body()).isEqualTo(status);
        JsonNode body = JSON.readTree(response.body());
        assertThat(body.path("status").asInt()).as(what).isEqualTo(status);
        assertThat(body.path("code").asString()).as(what).isEqualTo("NOTAUTH");
        assertThat(body.path("traceId").asString()).as(what).hasSize(32);
    }

    public static HttpResponse<String> send(int port, String method, String path, String token) {
        HttpRequest.Builder request = HttpRequest.newBuilder(URI.create("http://localhost:" + port + path))
                .header("Content-Type", "application/json")
                .header("Accept", "application/json");
        if (token != null) {
            request.header("Authorization", "Bearer " + token);
        }
        boolean hasBody = Set.of("POST", "PUT", "PATCH").contains(method);
        request.method(method, hasBody ? HttpRequest.BodyPublishers.ofString("{}") : HttpRequest.BodyPublishers.noBody());
        try {
            return HTTP.send(request.build(), HttpResponse.BodyHandlers.ofString());
        } catch (java.io.IOException e) {
            throw new IllegalStateException(e);
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new IllegalStateException(e);
        }
    }

    private static List<String> patterns(RequestMappingInfo info) {
        return new ArrayList<>(info.getPatternValues());
    }

    private static List<String> methods(RequestMappingInfo info) {
        Set<RequestMethod> methods = info.getMethodsCondition().getMethods();
        return methods.isEmpty() ? List.of("GET", "POST")
                : Arrays.stream(methods.toArray(RequestMethod[]::new)).map(Enum::name).toList();
    }
}
