package com.carddemo.card;

import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.boot.SpringApplication;
import org.springframework.boot.autoconfigure.SpringBootApplication;

/** card-service: schema `card`, owns CARDDATA (CVACT02Y); hosts COCRDLIC, COCRDSLC, COCRDUPC (ADR-0004). */
@SpringBootApplication
@NoCobolSource(reason = "Spring Boot entry point")
public class CardServiceApplication {

    public static void main(String[] args) {
        SpringApplication.run(CardServiceApplication.class, args);
    }
}
