package com.carddemo.auth;

import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.boot.SpringApplication;
import org.springframework.boot.autoconfigure.SpringBootApplication;

/** auth-service: schema `auth`, owns USRSEC (CSUSR01Y); hosts COSGN00C, COMEN01C, COADM01C, COUSR00C-COUSR03C (ADR-0004). */
@SpringBootApplication
@NoCobolSource(reason = "Spring Boot entry point")
public class AuthServiceApplication {

    public static void main(String[] args) {
        SpringApplication.run(AuthServiceApplication.class, args);
    }
}
