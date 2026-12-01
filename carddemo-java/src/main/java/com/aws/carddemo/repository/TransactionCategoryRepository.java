package com.aws.carddemo.repository;

import com.aws.carddemo.domain.TransactionCategory;
import com.aws.carddemo.domain.TransactionCategoryId;
import org.springframework.data.jpa.repository.JpaRepository;

public interface TransactionCategoryRepository extends JpaRepository<TransactionCategory, TransactionCategoryId> {
}
