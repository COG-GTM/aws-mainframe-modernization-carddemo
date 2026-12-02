package com.carddemo.transaction;

import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.boot.SpringApplication;
import org.springframework.boot.autoconfigure.SpringBootApplication;

/** transaction-service: schema `transaction`, owns TRANSACT (CVTRA05Y), TCATBALF (CVTRA01Y), DISCGRP (CVTRA02Y), TRANTYPE (CVTRA03Y), TRANCATG (CVTRA04Y) + outbox; hosts COTRN00C-COTRN02C, COBIL00C (ADR-0004). */
@SpringBootApplication
@NoCobolSource(reason = "Spring Boot entry point")
public class TransactionServiceApplication {

    public static void main(String[] args) {
        SpringApplication.run(TransactionServiceApplication.class, args);
    }
}
