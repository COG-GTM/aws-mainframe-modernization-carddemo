package com.aws.carddemo.security;

import com.aws.carddemo.domain.UserSecurity;
import com.aws.carddemo.repository.UserSecurityRepository;
import com.aws.carddemo.util.CobolText;
import org.springframework.security.core.userdetails.User;
import org.springframework.security.core.userdetails.UserDetails;
import org.springframework.security.core.userdetails.UserDetailsService;
import org.springframework.security.core.userdetails.UsernameNotFoundException;
import org.springframework.stereotype.Service;

/** EXEC CICS READ DATASET(USRSEC) RIDFLD(user id) - user ids are upper-cased like COSGN00C. */
@Service
public class UserSecurityDetailsService implements UserDetailsService {

    public static final String ROLE_ADMIN = "ADMIN";
    public static final String ROLE_USER = "USER";

    private final UserSecurityRepository users;

    public UserSecurityDetailsService(UserSecurityRepository users) {
        this.users = users;
    }

    @Override
    public UserDetails loadUserByUsername(String username) {
        UserSecurity u = users.findById(CobolText.upper(username == null ? "" : username.trim()))
                .orElseThrow(() -> new UsernameNotFoundException("User not found. Try again ..."));
        return User.withUsername(u.getUserId())
                .password(u.getPassword())
                .roles(roleFor(u.getUserType()))
                .build();
    }

    public static String roleFor(String userType) {
        return UserSecurity.TYPE_ADMIN.equals(userType) ? ROLE_ADMIN : ROLE_USER;
    }
}
