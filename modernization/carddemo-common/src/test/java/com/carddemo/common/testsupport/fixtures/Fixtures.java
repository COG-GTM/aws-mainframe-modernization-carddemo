package com.carddemo.common.testsupport.fixtures;

import com.carddemo.common.traceability.CobolRecord;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.common.traceability.NoCobolSource;

/** Classes that break (or satisfy) the ADR-0009 rules, for {@code CobolTraceabilityRulesTest}. */
@NoCobolSource(reason = "test fixtures")
public final class Fixtures {

    private Fixtures() {
    }

    @CobolSource(program = "CBACT04C", paragraph = "1300-COMPUTE-INTEREST")
    @CobolRecord(copybook = "CVACT01Y", record = "ACCOUNT-RECORD")
    public static final class Valid {
        @CobolSource(program = "POSTTRAN")
        public void job() {
        }
    }

    /** Processor whose method names only an Assembler module, which has no paragraphs. */
    @CobolSource(program = "COBDATFT")
    public static final class AssemblerModule implements java.util.function.Function<String, String> {
        @Override
        @CobolSource(program = "COBDATFT")
        public String apply(String codatecnRec) {
            return codatecnRec;
        }
    }

    @CobolSource(program = "COBDATFT", paragraph = "VALIDIN1")
    public static final class AssemblerParagraph {
    }

    public static final class Untraced {
    }

    @CobolSource(program = "NOPE00C")
    public static final class UnknownProgram {
    }

    @CobolSource(program = "CBACT04C", paragraph = "9999-NOT-A-PARAGRAPH")
    public static final class UnknownParagraph {
    }

    @NoCobolSource(reason = "method-level check")
    public static final class UnknownMethodParagraph {
        @CobolSource(program = "COSGN00C", paragraph = "NOT-THERE")
        public void signOn() {
        }
    }

    /** Stands in for a Spring Batch ItemProcessor (common has no Spring Batch dependency). */
    @CobolSource(program = "CBTRN02C")
    public static final class UntracedProcessor implements java.util.function.Function<String, String> {
        @Override
        public String apply(String record) {
            return record;
        }
    }

    @CobolSource(program = "CBTRN02C")
    public static final class ProgramOnlyProcessor implements java.util.function.Function<String, String> {
        @Override
        @CobolSource(program = "CBTRN02C")
        public String apply(String record) {
            return record;
        }
    }

    @CobolSource(program = "CBTRN02C")
    public static final class ParagraphProcessor implements java.util.function.Function<String, String> {
        @Override
        @CobolSource(program = "CBTRN02C", paragraph = "1500-VALIDATE-TRAN")
        public String apply(String record) {
            return record;
        }
    }

    @NoCobolSource(reason = "configuration")
    public static final class UntracedProcessorFactory {
        java.util.function.Function<String, String> postTransaction() {
            return record -> record;
        }
    }

    @CobolSource(program = "CBACT04C")
    @CobolRecord(copybook = "CVACT01Y", record = "NOT-A-RECORD")
    public static final class UnknownRecord {
    }
}
