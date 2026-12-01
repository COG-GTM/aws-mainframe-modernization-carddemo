package com.aws.carddemo.service;

import com.aws.carddemo.domain.UserSecurity;
import com.aws.carddemo.dto.SignonRequest;
import com.aws.carddemo.dto.SignonResponse;
import com.aws.carddemo.exception.CardDemoException;
import com.aws.carddemo.repository.UserSecurityRepository;
import com.aws.carddemo.util.CobolText;
import org.springframework.http.HttpStatus;
import org.springframework.security.crypto.password.PasswordEncoder;
import org.springframework.stereotype.Service;

/** COSGN00C - PROCESS-ENTER-KEY / READ-USER-SEC-FILE. */
@Service
public class SignonService {

    private final UserSecurityRepository users;
    private final PasswordEncoder passwordEncoder;

    public SignonService(UserSecurityRepository users, PasswordEncoder passwordEncoder) {
        this.users = users;
        this.passwordEncoder = passwordEncoder;
    }

    public SignonResponse signon(SignonRequest request) {
        String userId = request == null ? null : request.userId();
        String password = request == null ? null : request.password();
        if (CobolText.isBlank(userId)) {
            throw CardDemoException.invalid("Please enter User ID ...");
        }
        if (CobolText.isBlank(password)) {
            throw CardDemoException.invalid("Please enter Password ...");
        }
        UserSecurity user = users.findById(CobolText.upper(userId.trim()))
                .orElseThrow(() -> new CardDemoException(HttpStatus.UNAUTHORIZED, "User not found. Try again ..."));
        if (!passwordEncoder.matches(password, user.getPassword())) {
            throw new CardDemoException(HttpStatus.UNAUTHORIZED, "Wrong Password. Try again ...");
        }
        boolean admin = user.isAdmin();
        return new SignonResponse(user.getUserId(), user.getUserType(), user.getFirstName(), user.getLastName(),
                admin ? "COADM01C" : "COMEN01C", "/api/menu",
                "Signon successful - use HTTP Basic credentials on subsequent requests");
    }
}
