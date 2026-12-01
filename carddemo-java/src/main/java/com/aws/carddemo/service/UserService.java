package com.aws.carddemo.service;

import com.aws.carddemo.domain.UserSecurity;
import com.aws.carddemo.dto.PageResponse;
import com.aws.carddemo.dto.UserDto;
import com.aws.carddemo.dto.UserRequest;
import com.aws.carddemo.exception.CardDemoException;
import com.aws.carddemo.repository.UserSecurityRepository;
import com.aws.carddemo.util.CobolText;
import org.springframework.data.domain.PageRequest;
import org.springframework.security.crypto.password.PasswordEncoder;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/** COUSR00C (list), COUSR01C (add), COUSR02C (update), COUSR03C (delete). */
@Service
public class UserService {

    public static final int LIST_PAGE_SIZE = 10;

    private final UserSecurityRepository users;
    private final PasswordEncoder passwordEncoder;

    public UserService(UserSecurityRepository users, PasswordEncoder passwordEncoder) {
        this.users = users;
        this.passwordEncoder = passwordEncoder;
    }

    @Transactional(readOnly = true)
    public PageResponse<UserDto> list(String startUserId, int page, Integer size) {
        String start = startUserId == null ? "" : CobolText.upper(startUserId.trim());
        var result = users.findByUserIdGreaterThanEqualOrderByUserIdAsc(start,
                PageRequest.of(Math.max(page, 0), size == null ? LIST_PAGE_SIZE : Math.min(Math.max(size, 1), PageResponse.MAX_PAGE_SIZE)));
        return PageResponse.of(result.map(UserDto::of),
                result.isEmpty() ? "You are at the bottom of the page..." : null);
    }

    @Transactional(readOnly = true)
    public UserDto get(String userId) {
        return UserDto.of(read(userId));
    }

    @Transactional
    public UserDto add(UserRequest r) {
        required(r.firstName(), "First Name");
        required(r.lastName(), "Last Name");
        required(r.userId(), "User ID");
        required(r.password(), "Password");
        required(r.userType(), "User Type");
        String id = normalizeId(r.userId());
        validateType(r.userType());
        if (users.existsById(id)) {
            throw CardDemoException.duplicate("User ID already exist...");
        }
        UserSecurity u = new UserSecurity(id, r.firstName().trim(), r.lastName().trim(),
                passwordEncoder.encode(validPassword(r.password())), r.userType().trim().toUpperCase());
        users.save(u);
        return UserDto.of(u);
    }

    @Transactional
    public UserDto update(String userId, UserRequest r) {
        UserSecurity u = read(userId);
        required(r.firstName(), "First Name");
        required(r.lastName(), "Last Name");
        required(r.userType(), "User Type");
        validateType(r.userType());
        boolean modified = false;
        if (!r.firstName().trim().equals(u.getFirstName())) {
            u.setFirstName(r.firstName().trim());
            modified = true;
        }
        if (!r.lastName().trim().equals(u.getLastName())) {
            u.setLastName(r.lastName().trim());
            modified = true;
        }
        if (!r.userType().trim().toUpperCase().equals(u.getUserType())) {
            u.setUserType(r.userType().trim().toUpperCase());
            modified = true;
        }
        if (!CobolText.isBlank(r.password()) && !passwordEncoder.matches(r.password(), u.getPassword())) {
            u.setPassword(passwordEncoder.encode(validPassword(r.password())));
            modified = true;
        }
        if (!modified) {
            throw CardDemoException.invalid("Please modify to update ...");
        }
        users.save(u);
        return UserDto.of(u);
    }

    @Transactional
    public String delete(String userId) {
        UserSecurity u = read(userId);
        users.delete(u);
        return "User " + u.getUserId() + " has been deleted ...";
    }

    private UserSecurity read(String userId) {
        if (CobolText.isBlank(userId)) {
            throw CardDemoException.invalid("User ID can NOT be empty...");
        }
        return users.findById(normalizeId(userId))
                .orElseThrow(() -> CardDemoException.notFound("User ID NOT found..."));
    }

    private static String normalizeId(String userId) {
        String id = CobolText.upper(userId.trim());
        if (id.length() > 8) {
            throw CardDemoException.invalid("User ID can be at most 8 characters...");
        }
        return id;
    }

    /** SEC-USR-PWD is PIC X(08). */
    private static String validPassword(String password) {
        if (password.length() > 8) {
            throw CardDemoException.invalid("Password can be at most 8 characters...");
        }
        return password;
    }

    private static void validateType(String type) {
        String t = type.trim().toUpperCase();
        if (!UserSecurity.TYPE_ADMIN.equals(t) && !UserSecurity.TYPE_USER.equals(t)) {
            throw CardDemoException.invalid("User Type must be A (Admin) or U (User)...");
        }
    }

    private static void required(String v, String field) {
        if (CobolText.isBlank(v)) {
            throw CardDemoException.invalid(field + " can NOT be empty...");
        }
    }
}
