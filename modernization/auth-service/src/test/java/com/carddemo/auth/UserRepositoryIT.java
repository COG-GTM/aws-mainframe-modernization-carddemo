package com.carddemo.auth;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.auth.domain.User;
import com.carddemo.auth.domain.UserRepository;
import com.carddemo.common.testsupport.CarddemoPostgres;
import java.util.List;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.dao.OptimisticLockingFailureException;
import org.springframework.data.domain.Limit;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/** s3.2: {@link User} against the Flyway-built {@code auth.users} (ddl-auto=validate) and every USRSEC finder. */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.NONE)
class UserRepositoryIT {

    /** BCrypt-shaped placeholder that satisfies the column check; not a hash of any password. */
    private static final String HASH_SHAPE = "$2a$10$" + ".".repeat(53);

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "auth");
    }

    @Autowired
    UserRepository users;

    @BeforeEach
    void clear() {
        users.deleteAllInBatch();
    }

    @Test
    void browsePagesFollowByteOrderOfUserId() {
        for (String id : List.of("b", "ADMIN001", "a", "USER0001", "Z")) {
            users.save(user(id));
        }

        assertThat(ids(users.findByUsrIdGreaterThanEqualOrderByUsrIdAsc("", Limit.of(3))))
                .containsExactly("ADMIN001", "USER0001", "Z");
        assertThat(ids(users.findByUsrIdGreaterThanEqualOrderByUsrIdAsc("USER0001", Limit.of(10))))
                .containsExactly("USER0001", "Z", "a", "b");
        assertThat(ids(users.findByUsrIdLessThanOrderByUsrIdDesc("a", Limit.of(2))))
                .containsExactly("Z", "USER0001");
        assertThat(users.findById("ADMIN001")).get().extracting(User::getUsrType).isEqualTo("A");
    }

    @Test
    void staleRewriteIsRejectedByVersion() {
        users.save(user("USER0002"));
        User first = users.findById("USER0002").orElseThrow();
        User second = users.findById("USER0002").orElseThrow();

        first.setFirstName("FIRST");
        assertThat(users.save(first).getVersion()).isEqualTo(1L);

        second.setFirstName("SECOND");
        assertThatThrownBy(() -> users.save(second)).isInstanceOf(OptimisticLockingFailureException.class);
        assertThat(users.findById("USER0002").orElseThrow().getFirstName()).isEqualTo("FIRST");
    }

    private static User user(String id) {
        User u = new User(id);
        u.setPasswordHash(HASH_SHAPE);
        u.setUsrType(id.startsWith("ADMIN") ? "A" : "U");
        return u;
    }

    private static List<String> ids(List<User> page) {
        return page.stream().map(User::getUsrId).toList();
    }
}
