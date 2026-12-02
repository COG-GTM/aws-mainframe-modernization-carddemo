package com.carddemo.dataloader;

import static org.assertj.core.api.Assertions.assertThat;

import java.time.LocalDateTime;
import org.junit.jupiter.api.Test;

class TableAppenderTest {

    @Test
    void parsedTimestampFollowsRuleS() {
        LocalDateTime expected = LocalDateTime.of(2022, 7, 18, 13, 5, 9, 123456000);
        assertThat(TableAppender.parsedTimestamp("2022-07-18 13:05:09.123456")).isEqualTo(expected);
        assertThat(TableAppender.parsedTimestamp("2022-07-18-13.05.09.123456")).isEqualTo(expected);
        assertThat(TableAppender.parsedTimestamp("2022-07-18                ")).isEqualTo(expected.toLocalDate().atStartOfDay());
        assertThat(TableAppender.parsedTimestamp("                          ")).isNull();
        assertThat(TableAppender.parsedTimestamp("2022-02-30 00:00:00.000000")).isNull();
        assertThat(TableAppender.parsedTimestamp(null)).isNull();
    }
}
