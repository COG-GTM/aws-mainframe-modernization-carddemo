package com.aws.carddemo.repository;

import com.aws.carddemo.domain.Card;
import java.util.List;
import org.springframework.data.domain.Page;
import org.springframework.data.domain.Pageable;
import org.springframework.data.jpa.repository.JpaRepository;

public interface CardRepository extends JpaRepository<Card, String> {

    Page<Card> findByAccountId(Long accountId, Pageable pageable);

    List<Card> findByAccountIdOrderByCardNumber(Long accountId);
}
