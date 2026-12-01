package com.aws.carddemo.controller;

import com.aws.carddemo.dto.AccountDetails;
import com.aws.carddemo.dto.AccountUpdateRequest;
import com.aws.carddemo.service.AccountService;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PutMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

/** COACTVWC (CAVW) / COACTUPC (CAUP). */
@RestController
@RequestMapping("/api/accounts")
public class AccountController {

    private final AccountService accountService;

    public AccountController(AccountService accountService) {
        this.accountService = accountService;
    }

    @GetMapping("/{accountId}")
    public AccountDetails view(@PathVariable String accountId) {
        return accountService.view(accountId);
    }

    @PutMapping("/{accountId}")
    public AccountDetails update(@PathVariable String accountId, @RequestBody AccountUpdateRequest request) {
        return accountService.update(accountId, request);
    }
}
