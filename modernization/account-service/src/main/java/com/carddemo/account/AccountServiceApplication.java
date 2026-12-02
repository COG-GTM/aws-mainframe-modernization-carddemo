package com.carddemo.account;

import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.boot.SpringApplication;
import org.springframework.boot.autoconfigure.SpringBootApplication;

/** account-service: schema `account`, owns CUSTDATA (CVCUS01Y), ACCTDATA (CVACT01Y), CARDXREF (CVACT03Y) + posting ledger; hosts COACTVWC, COACTUPC (ADR-0004). */
@SpringBootApplication
@NoCobolSource(reason = "Spring Boot entry point")
public class AccountServiceApplication {

    public static void main(String[] args) {
        SpringApplication.run(AccountServiceApplication.class, args);
    }
}
