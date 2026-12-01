package com.aws.carddemo.security;

import com.aws.carddemo.util.CobolText;
import org.springframework.security.crypto.bcrypt.BCryptPasswordEncoder;
import org.springframework.security.crypto.password.PasswordEncoder;

/**
 * COSGN00C upper-cases the entered password (FUNCTION UPPER-CASE) before comparing it with
 * SEC-USR-PWD, so passwords are case-insensitive. Passwords are hashed with BCrypt instead of
 * being stored in clear text.
 */
public class UpperCasePasswordEncoder implements PasswordEncoder {

    private final PasswordEncoder delegate = new BCryptPasswordEncoder();

    @Override
    public String encode(CharSequence rawPassword) {
        return delegate.encode(CobolText.upper(rawPassword.toString()));
    }

    @Override
    public boolean matches(CharSequence rawPassword, String encodedPassword) {
        return rawPassword != null && encodedPassword != null
                && delegate.matches(CobolText.upper(rawPassword.toString()), encodedPassword);
    }
}
