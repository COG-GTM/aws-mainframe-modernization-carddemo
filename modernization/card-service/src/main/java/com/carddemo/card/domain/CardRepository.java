package com.carddemo.card.domain;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.domain.Limit;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.data.jpa.repository.Query;
import java.util.List;

/**
 * CARDDATA by primary key {@code CARD-NUM}, and the CARDAIX alternate index on {@code CARD-ACCT-ID}. Duplicates on the
 * AIX come back in {@code (acct_id, insert_seq)} order (L13); {@code card_num} is {@code COLLATE "C"} (L11).
 */
@CobolSource(program = "COCRDSLC", paragraph = "9100-GETCARD-BYACCTCARD")
public interface CardRepository extends JpaRepository<Card, String> {

    /** Every card of one account through CARDAIX, in AIX duplicate order. */
    @CobolSource(program = "COCRDSLC", paragraph = "9150-GETCARD-BYACCT")
    @Query("select c from Card c where c.acctId = :acctId order by c.acctId, c.insertSeq")
    List<Card> findAllByAcctId(Long acctId);

    /** {@code STARTBR} at {@code cardNum} (GTEQ) then {@code READNEXT} up to {@code limit} records. */
    @CobolSource(program = "COCRDLIC", paragraph = "9000-READ-FORWARD")
    List<Card> findByCardNumGreaterThanEqualOrderByCardNumAsc(String cardNum, Limit limit);

    /** {@code STARTBR} at {@code cardNum} then {@code READPREV} up to {@code limit} records, nearest first. */
    @CobolSource(program = "COCRDLIC", paragraph = "9100-READ-BACKWARDS")
    List<Card> findByCardNumLessThanOrderByCardNumDesc(String cardNum, Limit limit);
}
