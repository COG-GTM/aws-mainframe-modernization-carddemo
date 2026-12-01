package com.aws.carddemo.controller;

import com.aws.carddemo.dto.PageResponse;
import com.aws.carddemo.dto.TransactionAddRequest;
import com.aws.carddemo.dto.TransactionAddResponse;
import com.aws.carddemo.dto.TransactionDto;
import com.aws.carddemo.service.TransactionService;
import org.springframework.http.HttpStatus;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RequestParam;
import org.springframework.web.bind.annotation.ResponseStatus;
import org.springframework.web.bind.annotation.RestController;

/** COTRN00C (CT00) / COTRN01C (CT01) / COTRN02C (CT02). */
@RestController
@RequestMapping("/api/transactions")
public class TransactionController {

    private final TransactionService transactionService;

    public TransactionController(TransactionService transactionService) {
        this.transactionService = transactionService;
    }

    @GetMapping
    public PageResponse<TransactionDto> list(@RequestParam(required = false) String startTransactionId,
                                             @RequestParam(defaultValue = "0") int page,
                                             @RequestParam(required = false) Integer size) {
        return transactionService.list(startTransactionId, page, size);
    }

    @GetMapping("/{transactionId}")
    public TransactionDto view(@PathVariable String transactionId) {
        return transactionService.view(transactionId);
    }

    @PostMapping
    @ResponseStatus(HttpStatus.CREATED)
    public TransactionAddResponse add(@RequestBody TransactionAddRequest request) {
        return transactionService.add(request);
    }
}
