package com.aws.carddemo.service;

import com.aws.carddemo.domain.CardXref;
import com.aws.carddemo.domain.Transaction;
import com.aws.carddemo.dto.PageResponse;
import com.aws.carddemo.dto.TransactionAddRequest;
import com.aws.carddemo.dto.TransactionAddResponse;
import com.aws.carddemo.dto.TransactionDto;
import com.aws.carddemo.exception.CardDemoException;
import com.aws.carddemo.repository.CardXrefRepository;
import com.aws.carddemo.repository.TransactionRepository;
import com.aws.carddemo.util.CobolDates;
import com.aws.carddemo.util.CobolText;
import java.math.BigDecimal;
import java.util.regex.Pattern;
import org.springframework.data.domain.PageRequest;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/** COTRN00C (list), COTRN01C (view), COTRN02C (add). */
@Service
public class TransactionService {

    /** COTRN00C shows 10 transactions per page. */
    public static final int LIST_PAGE_SIZE = 10;
    /** COTRN02C amount edit: sign, 8 integer digits, decimal point, 2 decimals. */
    private static final Pattern AMOUNT = Pattern.compile("[+-]\\d{8}\\.\\d{2}");

    private final TransactionRepository transactions;
    private final CardXrefRepository xrefs;
    private final TransactionIdGenerator idGenerator;

    public TransactionService(TransactionRepository transactions, CardXrefRepository xrefs,
                              TransactionIdGenerator idGenerator) {
        this.transactions = transactions;
        this.xrefs = xrefs;
        this.idGenerator = idGenerator;
    }

    @Transactional(readOnly = true)
    public PageResponse<TransactionDto> list(String startTransactionId, int page, Integer size) {
        String start = startTransactionId == null ? "" : startTransactionId.trim();
        if (!start.isEmpty() && !CobolText.isNumeric(start)) {
            throw CardDemoException.invalid("Tran ID must be Numeric ...");
        }
        var result = transactions.findByTransactionIdGreaterThanEqualOrderByTransactionIdAsc(start,
                PageRequest.of(Math.max(page, 0), size == null ? LIST_PAGE_SIZE : Math.min(Math.max(size, 1), PageResponse.MAX_PAGE_SIZE)));
        return PageResponse.of(result.map(TransactionDto::of),
                result.isEmpty() ? "You are at the bottom of the page..." : null);
    }

    @Transactional(readOnly = true)
    public TransactionDto view(String transactionId) {
        if (CobolText.isBlank(transactionId)) {
            throw CardDemoException.invalid("Tran ID can NOT be empty...");
        }
        return transactions.findById(transactionId.trim()).map(TransactionDto::of)
                .orElseThrow(() -> CardDemoException.notFound("Transaction ID NOT found..."));
    }

    @Transactional
    public TransactionAddResponse add(TransactionAddRequest r) {
        CardXref xref = validateKeyFields(r);
        validateDataFields(r);
        if (!"Y".equalsIgnoreCase(trim(r.confirm()))) {
            if (CobolText.isBlank(r.confirm()) || "N".equalsIgnoreCase(trim(r.confirm()))) {
                throw CardDemoException.confirmationRequired("Confirm to add this transaction...");
            }
            throw CardDemoException.invalid("Invalid value. Valid values are (Y/N)...");
        }
        Transaction t = new Transaction();
        t.setTransactionId(idGenerator.next());
        t.setTypeCode(trim(r.typeCode()));
        t.setCategoryCode(Integer.parseInt(trim(r.categoryCode())));
        t.setSource(trim(r.source()));
        t.setDescription(trim(r.description()));
        t.setAmount(new BigDecimal(trim(r.amount())));
        t.setCardNumber(xref.getCardNumber());
        t.setMerchantId(Long.parseLong(trim(r.merchantId())));
        t.setMerchantName(trim(r.merchantName()));
        t.setMerchantCity(trim(r.merchantCity()));
        t.setMerchantZip(trim(r.merchantZip()));
        t.setOriginalTimestamp(trim(r.originalDate()));
        t.setProcessedTimestamp(trim(r.processedDate()));
        transactions.save(t);
        return new TransactionAddResponse(TransactionDto.of(t),
                "Transaction added successfully.  Your Tran ID is " + t.getTransactionId() + ".");
    }

    /** VALIDATE-INPUT-KEY-FIELDS: account id or card number, resolved through CXACAIX / CCXREF. */
    private CardXref validateKeyFields(TransactionAddRequest r) {
        if (!CobolText.isBlank(r.accountId())) {
            String v = trim(r.accountId());
            if (!CobolText.isNumeric(v) || v.length() > 11) {
                throw CardDemoException.invalid("Account ID must be Numeric...");
            }
            return xrefs.findFirstByAccount(Long.parseLong(v))
                    .orElseThrow(() -> CardDemoException.notFound("Account ID NOT found..."));
        }
        if (!CobolText.isBlank(r.cardNumber())) {
            String v = trim(r.cardNumber());
            if (!CobolText.isNumeric(v) || v.length() > 16) {
                throw CardDemoException.invalid("Card Number must be Numeric...");
            }
            return xrefs.findById(v).orElseThrow(() -> CardDemoException.notFound("Card Number NOT found..."));
        }
        throw CardDemoException.invalid("Account or Card Number must be entered...");
    }

    /** VALIDATE-INPUT-DATA-FIELDS - same order and messages as COTRN02C. */
    private static void validateDataFields(TransactionAddRequest r) {
        required(r.typeCode(), "Type CD");
        required(r.categoryCode(), "Category CD");
        required(r.source(), "Source");
        required(r.description(), "Description");
        required(r.amount(), "Amount");
        required(r.originalDate(), "Orig Date");
        required(r.processedDate(), "Proc Date");
        required(r.merchantId(), "Merchant ID");
        required(r.merchantName(), "Merchant Name");
        required(r.merchantCity(), "Merchant City");
        required(r.merchantZip(), "Merchant Zip");
        if (!CobolText.isNumeric(trim(r.typeCode())) || trim(r.typeCode()).length() > 2) {
            throw CardDemoException.invalid("Type CD must be Numeric...");
        }
        if (!CobolText.isNumeric(trim(r.categoryCode())) || trim(r.categoryCode()).length() > 4) {
            throw CardDemoException.invalid("Category CD must be Numeric...");
        }
        if (!AMOUNT.matcher(trim(r.amount())).matches()) {
            throw CardDemoException.invalid("Amount should be in format -99999999.99");
        }
        date(r.originalDate(), "Orig Date");
        date(r.processedDate(), "Proc Date");
        if (!CobolText.isNumeric(trim(r.merchantId())) || trim(r.merchantId()).length() > 9) {
            throw CardDemoException.invalid("Merchant ID must be Numeric...");
        }
    }

    private static void date(String v, String field) {
        if (!trim(v).matches("\\d{4}-\\d{2}-\\d{2}")) {
            throw CardDemoException.invalid(field + " should be in format YYYY-MM-DD");
        }
        if (!CobolDates.isValidDate(trim(v))) {
            throw CardDemoException.invalid(field + " - Not a valid date...");
        }
    }

    private static void required(String v, String field) {
        if (CobolText.isBlank(v)) {
            throw CardDemoException.invalid(field + " can NOT be empty...");
        }
    }

    private static String trim(String v) {
        return v == null ? "" : v.trim();
    }
}
