package com.carddemo.card.bulk;

import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.web.BulkLoadEndpoint;
import javax.sql.DataSource;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.web.bind.annotation.RestController;

/** {@link BulkLoadEndpoint} for schema {@code card}: batch-service loads cards (CBIMPORT) here (ADR-0004). */
@RestController
@CobolSource(program = "COMBTRAN", note = "STEP10 REPRO into TRANSACT; also CBIMPORT's loads and TRANBKP's reset")
public class CardBulkLoadController extends BulkLoadEndpoint {

    public CardBulkLoadController(DataSource dataSource, @Value("${carddemo.copybook-dir}") String copybookDir) {
        super(dataSource, "card", copybookDir);
    }
}
