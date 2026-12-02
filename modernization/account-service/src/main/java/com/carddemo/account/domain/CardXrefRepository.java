package com.carddemo.account.domain;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.data.jpa.repository.Query;
import java.util.List;
import java.util.Optional;

/**
 * CARDXREF by primary key {@code XREF-CARD-NUM}, and the CXACAIX alternate index on {@code XREF-ACCT-ID}. Duplicates on
 * the AIX come back in {@code (acct_id, insert_seq)} order, the order the cluster added them (L13).
 */
@CobolSource(program = "COTRN02C", paragraph = "READ-CCXREF-FILE")
public interface CardXrefRepository extends JpaRepository<CardXref, String> {

    /** Every cross-reference of one account through CXACAIX, in AIX duplicate order. */
    @CobolSource(program = "COACTVWC", paragraph = "9200-GETCARDXREF-BYACCT")
    @Query("select x from CardXref x where x.acctId = :acctId order by x.acctId, x.insertSeq")
    List<CardXref> findAllByAcctId(Long acctId);

    /** Keyed {@code READ} of CXACAIX: the first duplicate for the account. */
    @CobolSource(program = "COTRN02C", paragraph = "READ-CXACAIX-FILE")
    @CobolSource(program = "COBIL00C", paragraph = "READ-CXACAIX-FILE")
    Optional<CardXref> findFirstByAcctIdOrderByInsertSeqAsc(Long acctId);
}
