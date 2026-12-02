package com.carddemo.batch;

import com.carddemo.common.testsupport.CobolTraceabilityRules;
import org.junit.jupiter.api.Test;

class TraceabilityTest {

    @Test
    void everyClassNamesItsCobolSourceAndTheNamesExistInTheInventory() {
        CobolTraceabilityRules.check("com.carddemo.batch");
    }

    @Test
    void processorRuleNamesRealSpringBatchTypes() throws ClassNotFoundException {
        for (String type : CobolTraceabilityRules.BATCH_PROCESSOR_TYPES) {
            Class.forName(type);
        }
    }
}
