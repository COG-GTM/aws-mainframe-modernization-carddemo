package com.carddemo.batch.domain;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.jpa.repository.JpaRepository;
import java.util.List;

/**
 * DALYREJS records of one job instance.
 */
@CobolSource(program = "CBTRN02C", paragraph = "2500-WRITE-REJECT-REC")
public interface DalytranRejectRepository extends JpaRepository<DalytranReject, DalytranRecordId> {

    /** DALYREJS of one job instance, in the order CBTRN02C wrote them (input file order). */
    @CobolSource(program = "CBTRN02C", paragraph = "2500-WRITE-REJECT-REC")
    List<DalytranReject> findAllByIdJobInstanceIdOrderByIdRecordSeqAsc(Long jobInstanceId);
}
