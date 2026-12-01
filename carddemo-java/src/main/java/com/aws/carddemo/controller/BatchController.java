package com.aws.carddemo.controller;

import com.aws.carddemo.batch.BatchJobService;
import com.aws.carddemo.batch.JobRunResponse;
import java.util.Map;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

/** REST trigger for the batch jobs (admin only). */
@RestController
@RequestMapping("/api/batch")
public class BatchController {

    private final BatchJobService batch;

    public BatchController(BatchJobService batch) {
        this.batch = batch;
    }

    @GetMapping("/jobs")
    public Map<String, String> jobs() {
        return batch.available();
    }

    @PostMapping("/jobs/{jobName}")
    public JobRunResponse run(@PathVariable String jobName,
                              @RequestBody(required = false) Map<String, String> params) throws Exception {
        return batch.run(jobName, params);
    }

    @GetMapping("/executions/{executionId}")
    public JobRunResponse execution(@PathVariable long executionId) {
        return batch.execution(executionId);
    }
}
