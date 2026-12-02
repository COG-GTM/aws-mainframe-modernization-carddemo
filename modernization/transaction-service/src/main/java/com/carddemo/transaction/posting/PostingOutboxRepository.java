package com.carddemo.transaction.posting;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.jpa.repository.JpaRepository;

/** Posted TRAN-IDs of {@code transaction.posting_outbox}. */
@CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION")
public interface PostingOutboxRepository extends JpaRepository<PostingOutbox, String> {
}
