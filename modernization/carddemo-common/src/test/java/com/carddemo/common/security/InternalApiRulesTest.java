package com.carddemo.common.security;

import static org.assertj.core.api.Assertions.assertThatCode;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.common.security.fixtures.InternalControllers;
import com.carddemo.common.testsupport.InternalApiRules;
import com.tngtech.archunit.core.importer.ClassFileImporter;
import org.junit.jupiter.api.Test;

class InternalApiRulesTest {

    @Test
    void declaredInternalEndpointPasses() {
        assertThatCode(() -> InternalApiRules.internalEndpointsDeclareCallers()
                .check(new ClassFileImporter().importClasses(InternalControllers.Declared.class)))
                .doesNotThrowAnyException();
    }

    @Test
    void internalEndpointWithoutCallersFails() {
        assertThatThrownBy(() -> InternalApiRules.internalEndpointsDeclareCallers()
                .check(new ClassFileImporter().importClasses(InternalControllers.Undeclared.class)))
                .hasMessageContaining("(/internal/v1/open) is under /internal/v1 without @InternalApi(callers)");
    }

    @Test
    void internalApiOutsideInternalPathFails() {
        assertThatThrownBy(() -> InternalApiRules.internalEndpointsDeclareCallers()
                .check(new ClassFileImporter().importClasses(InternalControllers.MisplacedInternalApi.class)))
                .hasMessageContaining("is @InternalApi but not under /internal/v1");
    }
}
