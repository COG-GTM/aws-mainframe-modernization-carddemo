package com.aws.carddemo.controller;

import com.aws.carddemo.batch.BatchJobService;
import com.aws.carddemo.batch.BatchJobsConfig;
import com.aws.carddemo.batch.JobRunResponse;
import com.aws.carddemo.dto.ReportRequest;
import com.aws.carddemo.exception.CardDemoException;
import com.aws.carddemo.util.CobolDates;
import java.time.LocalDate;
import java.util.Map;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

/** CORPT00C (CR00): instead of writing JCL to the internal reader (TDQ JOBS) it runs transactionReportJob. */
@RestController
@RequestMapping("/api/reports")
public class ReportController {

    private final BatchJobService batch;

    public ReportController(BatchJobService batch) {
        this.batch = batch;
    }

    @PostMapping("/transactions")
    public JobRunResponse transactionReport(@RequestBody ReportRequest r) throws Exception {
        LocalDate today = LocalDate.now();
        String type = r.reportType() == null ? "" : r.reportType().trim().toUpperCase();
        String start;
        String end;
        switch (type) {
            case "MONTHLY" -> {
                start = today.withDayOfMonth(1).toString();
                end = today.withDayOfMonth(today.lengthOfMonth()).toString();
            }
            case "YEARLY" -> {
                start = today.withDayOfYear(1).toString();
                end = today.withMonth(12).withDayOfMonth(31).toString();
            }
            case "CUSTOM" -> {
                if (!CobolDates.isValidDate(r.startDate())) {
                    throw CardDemoException.invalid("Start Date - Not a valid date...");
                }
                if (!CobolDates.isValidDate(r.endDate())) {
                    throw CardDemoException.invalid("End Date - Not a valid date...");
                }
                start = r.startDate();
                end = r.endDate();
            }
            default -> throw CardDemoException.invalid("Select a report type to print report...");
        }
        if (!"Y".equalsIgnoreCase(r.confirm() == null ? "" : r.confirm().trim())) {
            throw CardDemoException.confirmationRequired("Please confirm to print the " + type + " report...");
        }
        return batch.run(BatchJobsConfig.TRANSACTION_REPORT, Map.of("startDate", start, "endDate", end));
    }
}
