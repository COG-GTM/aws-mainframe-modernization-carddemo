package com.carddemo.account;

import com.carddemo.common.testsupport.CobolTraceabilityRules;
import org.junit.jupiter.api.Test;

class TraceabilityTest {

    @Test
    void everyClassNamesItsCobolSourceAndTheNamesExistInTheInventory() {
        CobolTraceabilityRules.check("com.carddemo.account");
    }
}
