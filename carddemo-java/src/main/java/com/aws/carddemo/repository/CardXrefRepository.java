package com.aws.carddemo.repository;

import com.aws.carddemo.domain.CardXref;
import java.util.List;
import java.util.Optional;
import org.springframework.data.jpa.repository.JpaRepository;

public interface CardXrefRepository extends JpaRepository<CardXref, String> {

    /** Alternate index CXACAIX (account id -> xref). */
    List<CardXref> findByAccountIdOrderByCardNumber(Long accountId);

    default Optional<CardXref> findFirstByAccount(Long accountId) {
        return findByAccountIdOrderByCardNumber(accountId).stream().findFirst();
    }
}
