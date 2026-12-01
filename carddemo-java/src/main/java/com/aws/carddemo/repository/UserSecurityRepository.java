package com.aws.carddemo.repository;

import com.aws.carddemo.domain.UserSecurity;
import org.springframework.data.domain.Page;
import org.springframework.data.domain.Pageable;
import org.springframework.data.jpa.repository.JpaRepository;

public interface UserSecurityRepository extends JpaRepository<UserSecurity, String> {

    /** STARTBR/READNEXT on USRSEC from a given key (COUSR00C). */
    Page<UserSecurity> findByUserIdGreaterThanEqualOrderByUserIdAsc(String userId, Pageable pageable);
}
