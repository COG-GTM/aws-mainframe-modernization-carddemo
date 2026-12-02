package com.carddemo.transaction.bulk;

import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.web.BulkLoadEndpoint;
import javax.sql.DataSource;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.web.bind.annotation.RestController;

/** {@link BulkLoadEndpoint} for schema {@code transaction}: batch-service loads transactions (COMBTRAN, CBIMPORT; TRANBKP unload and delete) here (ADR-0004). */
@RestController
@CobolSource(program = "COMBTRAN", note = "STEP10 REPRO into TRANSACT; also CBIMPORT's loads and TRANBKP's reset")
public class TransactionBulkLoadController extends BulkLoadEndpoint {

    public TransactionBulkLoadController(DataSource dataSource, @Value("${carddemo.copybook-dir}") String copybookDir) {
        super(dataSource, "transaction", copybookDir);
    }
}
