package com.carddemo.common.security.app;

import com.carddemo.common.security.InternalApi;
import com.carddemo.common.security.ServiceTokens;
import java.util.Map;
import org.springframework.boot.autoconfigure.SpringBootApplication;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RestController;

/** A web app with the common auto-configuration only, standing in for any service (no database). */
@SpringBootApplication
public class InternalAuthTestApplication {

    @RestController
    public static class Endpoints {

        @PostMapping("/internal/v1/cycles")
        @InternalApi(callers = ServiceTokens.BATCH)
        public Map<String, Object> batchOnly(@RequestBody Map<String, Object> body) {
            return Map.of("ok", true);
        }

        @GetMapping("/internal/v1/accounts/{id}")
        @InternalApi(callers = {"card-service", ServiceTokens.BATCH})
        public Map<String, Object> shared(@PathVariable String id) {
            return Map.of("id", id);
        }

        @GetMapping("/api/v1/hello")
        public Map<String, Object> hello() {
            return Map.of("hello", "world");
        }
    }
}
