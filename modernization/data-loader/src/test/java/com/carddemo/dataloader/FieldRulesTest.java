package com.carddemo.dataloader;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import java.time.LocalDate;
import org.junit.jupiter.api.Test;
import org.springframework.security.crypto.bcrypt.BCrypt;

class FieldRulesTest {

    @Test
    void ruleDMapsBlanksZerosAndLowValuesToNullAndValidDatesToDate() {
        assertThat(FieldRules.date("          ", "F", "K")).isNull();
        assertThat(FieldRules.date("0000-00-00", "F", "K")).isNull();
        assertThat(FieldRules.date("0000000000", "F", "K")).isNull();
        assertThat(FieldRules.date("\0".repeat(10), "F", "K")).isNull();
        assertThat(FieldRules.date("2024-02-29", "F", "K")).isEqualTo(LocalDate.of(2024, 2, 29));
    }

    @Test
    void ruleDRejectsAnInvalidDateNamingKeyAndField() {
        assertThatThrownBy(() -> FieldRules.date("2025-02-29", "CARD-EXPIRAION-DATE", "4111000011112222"))
                .isInstanceOf(LoadException.class)
                .hasMessageContaining("key 4111000011112222")
                .hasMessageContaining("CARD-EXPIRAION-DATE")
                .hasMessageNotContaining("2025-02-29");
        assertThatThrownBy(() -> FieldRules.date("2025-04-31", "F", "K")).isInstanceOf(LoadException.class);
        assertThatThrownBy(() -> FieldRules.date("20250101  ", "F", "K")).isInstanceOf(LoadException.class);
        assertThatThrownBy(() -> FieldRules.date("----------", "F", "K")).isInstanceOf(LoadException.class);
        assertThatThrownBy(() -> FieldRules.date("00-0000-00", "F", "K")).isInstanceOf(LoadException.class);
    }

    @Test
    void ruleTTrimsTrailingSpacesAndMapsBlankOrLowValuesToNull() {
        assertThat(FieldRules.text("  AB  ", "F")).isEqualTo("  AB");
        assertThat(FieldRules.text("    ", "F")).isNull();
        assertThat(FieldRules.text("\0\0\0", "F")).isNull();
        assertThatThrownBy(() -> FieldRules.text("A\0B ", "F")).isInstanceOf(LoadException.class);
    }

    @Test
    void ruleKKeepsBlankKeysAsEmptyAndRejectsLowValues() {
        assertThat(FieldRules.key("01  ", "F")).isEqualTo("01");
        assertThat(FieldRules.key("    ", "F")).isEmpty();
        assertThatThrownBy(() -> FieldRules.key("\0\0", "F")).isInstanceOf(LoadException.class);
    }

    @Test
    void passwordsAreHashedUpperCasedWithCost12() {
        String hash = new PasswordHasher().hash("abc12345");
        assertThat(hash).matches("^\\$2[aby]\\$12\\$[./A-Za-z0-9]{53}$").doesNotContain("abc12345");
        assertThat(BCrypt.checkpw("ABC12345", hash)).isTrue();
        assertThat(BCrypt.checkpw("abc12345", hash)).isFalse();
    }
}
