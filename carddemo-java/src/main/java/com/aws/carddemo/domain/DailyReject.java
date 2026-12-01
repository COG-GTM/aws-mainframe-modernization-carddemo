package com.aws.carddemo.domain;

import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.GeneratedValue;
import jakarta.persistence.GenerationType;
import jakarta.persistence.Id;
import jakarta.persistence.Table;
import java.math.BigDecimal;

/** DALYREJS GDG written by CBTRN02C: rejected daily transaction + validation trailer. */
@Entity
@Table(name = "daily_reject")
public class DailyReject {

    @Id
    @GeneratedValue(strategy = GenerationType.IDENTITY)
    private Long id;

    @Column(name = "job_execution_id")
    private Long jobExecutionId;

    @Column(name = "tran_id", length = 16)
    private String transactionId;

    @Column(name = "card_num", length = 16)
    private String cardNumber;

    @Column(name = "amount", precision = 11, scale = 2)
    private BigDecimal amount;

    /** WS-VALIDATION-FAIL-REASON PIC 9(04). */
    @Column(name = "reason_code")
    private Integer reasonCode;

    /** WS-VALIDATION-FAIL-REASON-DESC PIC X(76). */
    @Column(name = "reason_desc", length = 76)
    private String reasonDescription;

    public DailyReject() {
    }

    public DailyReject(Long jobExecutionId, Transaction tran, int reasonCode, String reasonDescription) {
        this.jobExecutionId = jobExecutionId;
        this.transactionId = tran.getTransactionId();
        this.cardNumber = tran.getCardNumber();
        this.amount = tran.getAmount();
        this.reasonCode = reasonCode;
        this.reasonDescription = reasonDescription;
    }

    public Long getId() { return id; }
    public Long getJobExecutionId() { return jobExecutionId; }
    public String getTransactionId() { return transactionId; }
    public String getCardNumber() { return cardNumber; }
    public BigDecimal getAmount() { return amount; }
    public Integer getReasonCode() { return reasonCode; }
    public String getReasonDescription() { return reasonDescription; }
}
