package com.carddemo.batch.batchwindow;

import com.carddemo.common.error.CicsResp;
import com.carddemo.common.error.CicsRespException;
import com.carddemo.common.security.InternalApi;
import com.carddemo.common.traceability.CobolSource;
import java.util.List;
import java.util.Set;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.DeleteMapping;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.RestController;

/**
 * The batch window over HTTP: operators list and clear rows ({@code /api/v1/batch/windows}, exempt from the window
 * itself), and online services read the closed files ({@code /internal/v1/batch-window/closed-files}).
 */
@RestController
@CobolSource(program = "CLOSEFIL")
@CobolSource(program = "OPENFIL")
public class BatchWindowController {

    private final BatchWindow window;

    public BatchWindowController(BatchWindow window) {
        this.window = window;
    }

    @GetMapping("/api/v1/batch/windows")
    @CobolSource(program = "CLOSEFIL", note = "CEMT INQUIRE FILE: which files the batch window holds closed")
    public List<BatchWindow.Window> windows() {
        return window.windows();
    }

    @DeleteMapping("/api/v1/batch/windows/{jobInstanceId}")
    @CobolSource(program = "OPENFIL", note = "operator recovery: CEMT SET FILE OPEN for a stuck flow")
    public ResponseEntity<Void> clear(@PathVariable long jobInstanceId) {
        if (!window.open(jobInstanceId)) {
            throw new CicsRespException(CicsResp.NOTFND, "No batch window for job instance " + jobInstanceId,
                    "OPENFIL", "");
        }
        return ResponseEntity.noContent().build();
    }

    @GetMapping("/internal/v1/batch-window/closed-files")
    @InternalApi(callers = {"auth-service", "account-service", "transaction-service"})
    @CobolSource(program = "CLOSEFIL", note = "the files online requests must treat as NOTOPEN")
    public Set<String> closedFiles() {
        return window.closedFiles();
    }
}
