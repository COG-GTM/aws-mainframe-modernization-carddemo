package com.aws.carddemo.batch;

import java.time.LocalDateTime;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.springframework.batch.core.JobExecution;

public record JobRunResponse(Long executionId, String jobName, String status, String exitCode, String exitDescription,
                             LocalDateTime startTime, LocalDateTime endTime, List<StepSummary> steps) {

    public record StepSummary(String stepName, String status, String exitCode, long readCount, long writeCount,
                              Map<String, Object> results) {
    }

    public static JobRunResponse of(JobExecution e) {
        List<StepSummary> steps = e.getStepExecutions().stream().map(s -> {
            Map<String, Object> results = new LinkedHashMap<>();
            s.getExecutionContext().entrySet().stream()
                    .filter(en -> !en.getKey().startsWith("batch."))
                    .forEach(en -> results.put(en.getKey(), en.getValue()));
            return new StepSummary(s.getStepName(), s.getStatus().name(), s.getExitStatus().getExitCode(),
                    s.getReadCount(), s.getWriteCount(), results);
        }).toList();
        return new JobRunResponse(e.getId(), e.getJobInstance().getJobName(), e.getStatus().name(),
                e.getExitStatus().getExitCode(), firstLine(e.getExitStatus().getExitDescription()), e.getStartTime(),
                e.getEndTime(), steps);
    }

    /** Exception summary only; the stack trace stays in the server log. */
    private static String firstLine(String description) {
        return description == null ? null : description.lines().findFirst().orElse("");
    }
}
