package com.carddemo.batch.schedule;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import java.time.LocalDate;
import java.time.YearMonth;
import org.junit.jupiter.api.Test;

class MonthlyCycleCalendarTest {

    @Test
    void theDefaultIsTheMonthsLastBusinessDay() {
        MonthlyCycleCalendar calendar = new MonthlyCycleCalendar(MonthlyCycleCalendar.MONTH_END_BUSINESS_DAY);
        // 2022-07-31 is a Sunday
        assertThat(calendar.cycleDate(YearMonth.of(2022, 7))).isEqualTo(LocalDate.of(2022, 7, 29));
        assertThat(calendar.cycleDate(YearMonth.of(2022, 6))).isEqualTo(LocalDate.of(2022, 6, 30));
        assertThat(calendar.isCycleDate(LocalDate.of(2022, 7, 18))).isFalse();
    }

    @Test
    void monthEndAndADayOfTheMonth() {
        assertThat(new MonthlyCycleCalendar("month-end").cycleDate(YearMonth.of(2022, 7)))
                .isEqualTo(LocalDate.of(2022, 7, 31));
        assertThat(new MonthlyCycleCalendar("31").cycleDate(YearMonth.of(2022, 2)))
                .isEqualTo(LocalDate.of(2022, 2, 28));
        assertThat(new MonthlyCycleCalendar("18").isCycleDate(LocalDate.of(2022, 7, 18))).isTrue();
    }

    @Test
    void anUnknownRuleIsRefused() {
        assertThatThrownBy(() -> new MonthlyCycleCalendar("WEEKLY")).isInstanceOf(IllegalArgumentException.class);
        assertThatThrownBy(() -> new MonthlyCycleCalendar("32")).isInstanceOf(IllegalArgumentException.class);
    }
}
