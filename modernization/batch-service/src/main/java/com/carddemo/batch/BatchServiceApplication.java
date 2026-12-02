package com.carddemo.batch;

import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.boot.SpringApplication;
import org.springframework.boot.autoconfigure.SpringBootApplication;

/** batch-service: schema `batch`, owns GDG catalog, work datasets, Spring Batch JobRepository; hosts CORPT00C and all batch programs (ADR-0004). */
@SpringBootApplication
@NoCobolSource(reason = "Spring Boot entry point")
public class BatchServiceApplication {

    public static void main(String[] args) {
        SpringApplication.run(BatchServiceApplication.class, args);
    }
}
