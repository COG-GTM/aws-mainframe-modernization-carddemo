package com.carddemo.common.testsupport;

import static org.assertj.core.api.Assertions.assertThatCode;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.common.testsupport.fixtures.Fixtures;
import com.tngtech.archunit.core.domain.JavaClasses;
import com.tngtech.archunit.core.importer.ClassFileImporter;
import java.util.List;
import org.junit.jupiter.api.Test;

class CobolTraceabilityRulesTest {

    private static JavaClasses of(Class<?>... types) {
        return new ClassFileImporter().importClasses(types);
    }

    @Test
    void validAnnotationsPass() {
        assertThatCode(() -> CobolTraceabilityRules.rules().forEach(r -> r.check(of(Fixtures.Valid.class))))
                .doesNotThrowAnyException();
    }

    @Test
    void classWithoutAnnotationFails() {
        assertThatThrownBy(() -> CobolTraceabilityRules.everyClassIsTraced().check(of(Fixtures.Untraced.class)))
                .isInstanceOf(AssertionError.class)
                .hasMessageContaining("Untraced");
    }

    @Test
    void unknownProgramFails() {
        assertThatThrownBy(() -> CobolTraceabilityRules.cobolNamesExistInInventory().check(of(Fixtures.UnknownProgram.class)))
                .hasMessageContaining("program NOPE00C is not in the inventory");
    }

    @Test
    void unknownParagraphFails() {
        assertThatThrownBy(() -> CobolTraceabilityRules.cobolNamesExistInInventory().check(of(Fixtures.UnknownParagraph.class)))
                .hasMessageContaining("paragraph CBACT04C 9999-NOT-A-PARAGRAPH is not in the inventory");
    }

    @Test
    void unknownMethodParagraphFails() {
        assertThatThrownBy(() -> CobolTraceabilityRules.cobolNamesExistInInventory()
                .check(of(Fixtures.UnknownMethodParagraph.class)))
                .hasMessageContaining("paragraph COSGN00C NOT-THERE is not in the inventory");
    }

    @Test
    void untracedProcessorMethodFails() {
        assertThatThrownBy(() -> CobolTraceabilityRules.publicMethodsAreTraced(List.of("java.util.function.Function"))
                .check(of(Fixtures.UntracedProcessor.class)))
                .hasMessageContaining("UntracedProcessor.apply");
    }

    @Test
    void processorMethodNamingOnlyTheProgramFails() {
        assertThatThrownBy(() -> CobolTraceabilityRules.publicMethodsAreTraced(List.of("java.util.function.Function"))
                .check(of(Fixtures.ProgramOnlyProcessor.class)))
                .hasMessageContaining("@CobolSource(CBTRN02C) needs a paragraph");
    }

    @Test
    void processorMethodNamingAParagraphPasses() {
        assertThatCode(() -> CobolTraceabilityRules.publicMethodsAreTraced(List.of("java.util.function.Function"))
                .check(of(Fixtures.ParagraphProcessor.class)))
                .doesNotThrowAnyException();
    }

    @Test
    void untracedProcessorFactoryMethodFails() {
        assertThatThrownBy(() -> CobolTraceabilityRules.processorFactoryMethodsAreTraced(List.of("java.util.function.Function"))
                .check(of(Fixtures.UntracedProcessorFactory.class)))
                .hasMessageContaining("UntracedProcessorFactory.postTransaction");
    }

    @Test
    void unknownCopybookRecordFails() {
        assertThatThrownBy(() -> CobolTraceabilityRules.cobolNamesExistInInventory().check(of(Fixtures.UnknownRecord.class)))
                .hasMessageContaining("@CobolRecord CVACT01Y / NOT-A-RECORD is not in the inventory");
    }

    @Test
    void assemblerModuleIsAKnownName() {
        assertThatCode(() -> CobolTraceabilityRules.rules().forEach(r -> r.check(of(Fixtures.AssemblerModule.class))))
                .doesNotThrowAnyException();
        assertThatCode(() -> CobolTraceabilityRules.publicMethodsAreTraced(List.of("java.util.function.Function"))
                .check(of(Fixtures.AssemblerModule.class)))
                .doesNotThrowAnyException();
    }

    @Test
    void assemblerModuleHasNoParagraphs() {
        assertThatThrownBy(() -> CobolTraceabilityRules.cobolNamesExistInInventory()
                .check(of(Fixtures.AssemblerParagraph.class)))
                .hasMessageContaining("Assembler module COBDATFT has no paragraphs (VALIDIN1)");
    }
}
