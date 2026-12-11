package com.carddemo.batch.intcalc.job;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.math.BigDecimal;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

class InterestCalculatorTest {

    @ParameterizedTest(name = "{0} at {1}% -> {2}")
    @CsvSource({
            "1000.00, 15.00, 12.50",
            "1234.56, 15.00, 15.43",   // 15.432 truncated, not rounded
            "1234.59, 25.00, 25.72",   // 25.720625
            "999.99, 18.99, 15.82",    // 15.824841...
            "100.00, 0.01, 0.00",      // 0.000833 truncates to zero
            "-1234.56, 15.00, -15.43", // truncation is toward zero for credits
            "0.00, 25.00, 0.00",
            "999999999.99, 9999.99, 333324999.91" // 8333324999.91: high-order digit lost (PIC S9(09)V99)
    })
    void computesMonthlyInterestWithCobolTruncation(String balance, String rate, String expected) {
        BigDecimal actual = InterestCalculator.monthlyInterest(new BigDecimal(balance), new BigDecimal(rate));
        assertEquals(new BigDecimal(expected), actual);
    }
}
