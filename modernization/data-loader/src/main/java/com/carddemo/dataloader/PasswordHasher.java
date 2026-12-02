package com.carddemo.dataloader;

import com.carddemo.common.traceability.CobolSource;
import java.util.Locale;
import org.springframework.security.crypto.bcrypt.BCryptPasswordEncoder;

/**
 * Rule P / architecture §10: the USRSEC clear-text password becomes a BCrypt (cost 12) hash of its upper-cased value,
 * the comparison COSGN00C makes after {@code FUNCTION UPPER-CASE} of the entered password. The clear text is never
 * stored, logged or returned.
 */
@CobolSource(program = "COSGN00C", paragraph = "PROCESS-ENTER-KEY")
@CobolSource(program = "DUSRSECJ")
final class PasswordHasher {

    static final int COST = 12;

    private final BCryptPasswordEncoder encoder;

    PasswordHasher() {
        this(COST);
    }

    PasswordHasher(int cost) {
        this.encoder = new BCryptPasswordEncoder(cost);
    }

    String hash(String clearText) {
        return encoder.encode(clearText.stripTrailing().toUpperCase(Locale.ROOT));
    }
}
