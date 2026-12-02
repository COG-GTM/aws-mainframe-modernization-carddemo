package com.carddemo.auth;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.common.testsupport.CarddemoPostgres;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.dao.DataIntegrityViolationException;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/** s3.1: USRSEC (CSUSR01Y) in the auth schema; SEC-USR-PWD is only ever stored as a BCrypt hash. */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.NONE)
class AuthVsamSchemaIT {

    /** Well-formed BCrypt value that is not the hash of any real password. */
    private static final String HASH_SHAPE = "$2a$10$" + ".".repeat(53);

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "auth");
    }

    @Autowired
    JdbcTemplate jdbc;

    @BeforeEach
    void clear() {
        jdbc.execute("TRUNCATE users");
    }

    @Test
    void userIdsBrowseInAsciiByteOrder() {
        for (String id : new String[] {"user0001", "ADMIN001", "admin001", "USER0001", "1USER"}) {
            jdbc.update("INSERT INTO users (usr_id, password_hash, usr_type) VALUES (?, ?, 'U')", id, HASH_SHAPE);
        }
        assertThat(jdbc.queryForList("SELECT usr_id FROM users ORDER BY usr_id", String.class))
                .containsExactly("1USER", "ADMIN001", "USER0001", "admin001", "user0001");
        assertThat(jdbc.queryForObject("SELECT version FROM users WHERE usr_id = 'ADMIN001'", Long.class)).isZero();
    }

    @Test
    void clearTextPasswordsAndDuplicateIdsAreRejected() {
        assertThatThrownBy(() -> jdbc.update("INSERT INTO users (usr_id, password_hash) VALUES ('U1', 'PASSWORD')"))
                .isInstanceOf(DataIntegrityViolationException.class);
        jdbc.update("INSERT INTO users (usr_id, password_hash) VALUES ('U1', ?)", HASH_SHAPE);
        assertThatThrownBy(() -> jdbc.update("INSERT INTO users (usr_id, password_hash) VALUES ('U1', ?)",
                HASH_SHAPE)).isInstanceOf(DataIntegrityViolationException.class);
    }
}
