package com.carddemo.auth.domain;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.domain.Limit;
import org.springframework.data.jpa.repository.JpaRepository;
import java.util.List;

/**
 * USRSEC by primary key. {@code usr_id} is {@code COLLATE "C"}, so keyset pages follow byte order like the
 * KSDS browse (L11).
 */
@CobolSource(program = "COSGN00C", paragraph = "READ-USER-SEC-FILE")
public interface UserRepository extends JpaRepository<User, String> {

    /** {@code STARTBR} at {@code usrId} (GTEQ) then {@code READNEXT} up to {@code limit} records. */
    @CobolSource(program = "COUSR00C", paragraph = "PROCESS-PAGE-FORWARD")
    List<User> findByUsrIdGreaterThanEqualOrderByUsrIdAsc(String usrId, Limit limit);

    /** {@code STARTBR} at {@code usrId} then {@code READPREV} up to {@code limit} records, nearest first. */
    @CobolSource(program = "COUSR00C", paragraph = "PROCESS-PAGE-BACKWARD")
    List<User> findByUsrIdLessThanOrderByUsrIdDesc(String usrId, Limit limit);
}
