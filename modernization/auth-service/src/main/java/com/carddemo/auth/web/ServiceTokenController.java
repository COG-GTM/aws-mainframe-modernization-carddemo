package com.carddemo.auth.web;

import com.carddemo.auth.service.ServiceSigningKey;
import com.carddemo.auth.service.ServiceTokenIssuer;
import com.carddemo.common.error.CicsResp;
import com.carddemo.common.error.CicsRespException;
import com.carddemo.common.traceability.NoCobolSource;
import java.nio.charset.StandardCharsets;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.Map;
import org.springframework.http.CacheControl;
import org.springframework.http.HttpHeaders;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestHeader;
import org.springframework.web.bind.annotation.RequestParam;
import org.springframework.web.bind.annotation.RestController;

/**
 * {@code POST /oauth2/token} (client-credentials grant, HTTP Basic client authentication) and
 * {@code GET /.well-known/jwks.json} (ADR-0008 / architecture §10). Neither is proxied by web.
 */
@RestController
@NoCobolSource(reason = "ADR-0008 / architecture §10: client-credentials endpoint and JWKS for service JWTs")
public class ServiceTokenController {

    private final ServiceTokenIssuer issuer;
    private final ServiceSigningKey key;

    public ServiceTokenController(ServiceTokenIssuer issuer, ServiceSigningKey key) {
        this.issuer = issuer;
        this.key = key;
    }

    @PostMapping(path = "/oauth2/token", consumes = MediaType.APPLICATION_FORM_URLENCODED_VALUE)
    public ResponseEntity<Map<String, Object>> token(
            @RequestHeader(name = HttpHeaders.AUTHORIZATION, required = false) String authorization,
            @RequestParam(name = "grant_type", required = false) String grantType,
            @RequestParam(name = "audience", required = false) String audience,
            @RequestParam(name = "identity", required = false) String identity,
            @RequestParam(name = "job_name", required = false) String jobName,
            @RequestParam(name = "job_execution_id", required = false) Long jobExecutionId) {
        String[] client = basic(authorization);
        if (client == null || !issuer.authenticate(client[0], client[1])) {
            throw CicsRespException.notAuthenticated("Invalid client credentials");
        }
        if (!"client_credentials".equals(grantType)) {
            throw new CicsRespException(CicsResp.VALIDATION, "grant_type must be client_credentials", null, null);
        }
        ServiceTokenIssuer.Issued issued = issuer.issue(client[0], audience, identity, jobName, jobExecutionId);
        Map<String, Object> body = new LinkedHashMap<>();
        body.put("access_token", issued.token());
        body.put("token_type", "Bearer");
        body.put("expires_in", issued.ttl().toSeconds());
        return ResponseEntity.ok().cacheControl(CacheControl.noStore()).body(body);
    }

    @GetMapping("/.well-known/jwks.json")
    public Map<String, Object> jwks() {
        return key.publicJwkSet();
    }

    private static String[] basic(String authorization) {
        if (authorization == null || !authorization.regionMatches(true, 0, "Basic ", 0, 6)) {
            return null;
        }
        try {
            String decoded = new String(Base64.getDecoder().decode(authorization.substring(6).trim()),
                    StandardCharsets.UTF_8);
            int colon = decoded.indexOf(':');
            return colon < 0 ? null : new String[] {decoded.substring(0, colon), decoded.substring(colon + 1)};
        } catch (IllegalArgumentException e) {
            return null;
        }
    }
}
