package com.aws.carddemo.repository;

import com.aws.carddemo.domain.DailyReject;
import java.util.List;
import org.springframework.data.jpa.repository.JpaRepository;

public interface DailyRejectRepository extends JpaRepository<DailyReject, Long> {

    List<DailyReject> findByJobExecutionIdOrderById(Long jobExecutionId);
}
