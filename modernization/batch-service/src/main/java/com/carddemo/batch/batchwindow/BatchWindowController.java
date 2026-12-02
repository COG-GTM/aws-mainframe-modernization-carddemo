package com.carddemo.batch.batchwindow;

import com.carddemo.common.security.InternalApi;
import com.carddemo.common.traceability.CobolSource;
import java.util.Set;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.RestController;

/**
 * Online services read the closed files ({@code /internal/v1/batch-window/closed-files}). Files open and close only
 * through the CLOSEFIL/OPENFIL jobs, as on z/OS: {@code --job=CLOSEFIL --param=WINDOW=<id>} and
 * {@code --job=OPENFIL --param=WINDOW=<id>}, with a fresh id per window.
 */
@RestController
@CobolSource(program = "CLOSEFIL")
public class BatchWindowController {

    private final BatchWindow window;

    public BatchWindowController(BatchWindow window) {
        this.window = window;
    }

    @GetMapping("/internal/v1/batch-window/closed-files")
    @InternalApi(callers = {"auth-service", "account-service", "transaction-service"})
    @CobolSource(program = "CLOSEFIL", note = "the files online requests must treat as NOTOPEN")
    public Set<String> closedFiles() {
        return window.closedFiles();
    }
}
