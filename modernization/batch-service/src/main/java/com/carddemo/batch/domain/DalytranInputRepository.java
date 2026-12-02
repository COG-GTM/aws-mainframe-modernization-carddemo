package com.carddemo.batch.domain;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.jpa.repository.JpaRepository;
import java.util.List;

/**
 * Staged DALYTRAN records of one job instance.
 */
@CobolSource(program = "CBTRN02C", paragraph = "0000-DALYTRAN-OPEN")
public interface DalytranInputRepository extends JpaRepository<DalytranInput, DalytranRecordId> {

    /** Sequential read of the DALYTRAN file: one job instance, in file order (L23). */
    @CobolSource(program = "CBTRN02C", paragraph = "1000-DALYTRAN-GET-NEXT")
    List<DalytranInput> findAllByIdJobInstanceIdOrderByIdRecordSeqAsc(Long jobInstanceId);
}
