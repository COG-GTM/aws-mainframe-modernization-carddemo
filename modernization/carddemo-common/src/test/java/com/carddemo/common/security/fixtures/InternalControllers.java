package com.carddemo.common.security.fixtures;

import com.carddemo.common.security.InternalApi;
import com.carddemo.common.security.ServiceTokens;
import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

public final class InternalControllers {

    private InternalControllers() {
    }

    @RestController
    @RequestMapping("/internal/v1/things")
    @InternalApi(callers = ServiceTokens.BATCH)
    @NoCobolSource(reason = "fixture")
    public static class Declared {
        @PostMapping
        public String post() {
            return "ok";
        }
    }

    @RestController
    @RequestMapping("/internal/v1/open")
    @NoCobolSource(reason = "fixture")
    public static class Undeclared {
        @GetMapping
        public String get() {
            return "ok";
        }
    }

    @RestController
    @NoCobolSource(reason = "fixture")
    public static class MisplacedInternalApi {
        @InternalApi(callers = ServiceTokens.BATCH)
        @GetMapping("/api/v1/thing")
        public String get() {
            return "ok";
        }
    }
}
