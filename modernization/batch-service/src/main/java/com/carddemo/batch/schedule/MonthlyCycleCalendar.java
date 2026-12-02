package com.carddemo.batch.schedule;

import com.carddemo.common.traceability.CobolSource;
import java.time.DayOfWeek;
import java.time.LocalDate;
import java.time.YearMonth;
import java.util.Locale;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.stereotype.Component;

/**
 * The calendar condition of the monthly jobs NIGHTLY runs (CardDemo.controlm folder MONTHLY-InterestCalculation,
 * CardDemo.ca7 statements): INTCALC and CREASTMT run on the cycle month's cycle date only.
 * {@code carddemo.batch.schedule.monthly-cycle} is {@code MONTH-END-BUSINESS-DAY} (default: the month's last Monday to
 * Friday), {@code MONTH-END} (its last day) or a day of the month {@code 1}..{@code 31} (the last day in a shorter month).
 */
@Component
@CobolSource(program = "INTCALC", note = "CardDemo.controlm MONTHLY-InterestCalculation: monthly calendar")
public class MonthlyCycleCalendar {

    public static final String MONTH_END_BUSINESS_DAY = "MONTH-END-BUSINESS-DAY";
    public static final String MONTH_END = "MONTH-END";

    private final String rule;

    public MonthlyCycleCalendar(
            @Value("${carddemo.batch.schedule.monthly-cycle:" + MONTH_END_BUSINESS_DAY + "}") String rule) {
        this.rule = rule.strip().toUpperCase(Locale.ROOT);
        cycleDate(YearMonth.of(2000, 1));
    }

    public String rule() {
        return rule;
    }

    public LocalDate cycleDate(YearMonth month) {
        switch (rule) {
            case MONTH_END:
                return month.atEndOfMonth();
            case MONTH_END_BUSINESS_DAY:
                LocalDate day = month.atEndOfMonth();
                while (day.getDayOfWeek() == DayOfWeek.SATURDAY || day.getDayOfWeek() == DayOfWeek.SUNDAY) {
                    day = day.minusDays(1);
                }
                return day;
            default:
                int dayOfMonth;
                try {
                    dayOfMonth = Integer.parseInt(rule);
                } catch (NumberFormatException e) {
                    dayOfMonth = 0;
                }
                if (dayOfMonth < 1 || dayOfMonth > 31) {
                    throw new IllegalArgumentException("carddemo.batch.schedule.monthly-cycle must be "
                            + MONTH_END_BUSINESS_DAY + ", " + MONTH_END + " or a day of the month 1..31: " + rule);
                }
                return month.atDay(Math.min(dayOfMonth, month.lengthOfMonth()));
        }
    }

    public boolean isCycleDate(LocalDate date) {
        return date.equals(cycleDate(YearMonth.from(date)));
    }
}
