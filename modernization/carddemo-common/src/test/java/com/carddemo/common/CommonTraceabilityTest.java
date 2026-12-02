package com.carddemo.common;

import com.carddemo.common.testsupport.CobolTraceabilityRules;
import org.junit.jupiter.api.Test;

class CommonTraceabilityTest {

    @Test
    void everyClassNamesItsCobolSourceAndTheNamesExistInTheInventory() {
        CobolTraceabilityRules.check("com.carddemo.common");
    }
}
