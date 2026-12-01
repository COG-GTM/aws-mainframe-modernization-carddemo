package com.aws.carddemo.dto;

/** CORPT0AI: MONTHLY / YEARLY / CUSTOM report selection, custom start/end dates, CONFIRM. */
public record ReportRequest(String reportType, String startDate, String endDate, String confirm) {
}
