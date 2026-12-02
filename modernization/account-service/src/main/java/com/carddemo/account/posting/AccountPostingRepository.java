package com.carddemo.account.posting;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.jpa.repository.JpaRepository;

/** Posted TRAN-IDs of {@code account.account_postings}. */
@CobolSource(program = "CBTRN02C", paragraph = "2800-UPDATE-ACCOUNT-REC")
public interface AccountPostingRepository extends JpaRepository<AccountPosting, String> {
}
