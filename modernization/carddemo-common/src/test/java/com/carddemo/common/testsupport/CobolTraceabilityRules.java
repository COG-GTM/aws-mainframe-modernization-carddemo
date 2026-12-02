package com.carddemo.common.testsupport;

import static com.tngtech.archunit.lang.syntax.ArchRuleDefinition.classes;
import static com.tngtech.archunit.lang.syntax.ArchRuleDefinition.methods;

import com.carddemo.common.traceability.CobolRecord;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.common.traceability.CobolSources;
import com.carddemo.common.traceability.NoCobolSource;
import com.tngtech.archunit.core.domain.JavaClass;
import com.tngtech.archunit.core.domain.JavaClasses;
import com.tngtech.archunit.core.domain.JavaMethod;
import com.tngtech.archunit.core.importer.ClassFileImporter;
import com.tngtech.archunit.core.importer.ImportOption;
import com.tngtech.archunit.lang.ArchCondition;
import com.tngtech.archunit.lang.ArchRule;
import com.tngtech.archunit.lang.ConditionEvents;
import com.tngtech.archunit.lang.SimpleConditionEvent;
import java.util.List;
import org.springframework.stereotype.Service;

/** ADR-0009 rules, run by every module's {@code TraceabilityTest}. */
public final class CobolTraceabilityRules {

    private CobolTraceabilityRules() {
    }

    /** Checks every rule against the module's main classes under {@code rootPackage}. */
    public static void check(String rootPackage) {
        JavaClasses imported = new ClassFileImporter()
                .withImportOption(ImportOption.Predefined.DO_NOT_INCLUDE_TESTS)
                .importPackages(rootPackage);
        rules().forEach(rule -> rule.check(imported));
    }

    public static List<ArchRule> rules() {
        return List.of(everyClassIsTraced(), cobolNamesExistInInventory(), publicServiceMethodsAreTraced());
    }

    /** Every class carries {@code @CobolSource} or {@code @NoCobolSource(reason)}. */
    public static ArchRule everyClassIsTraced() {
        return classes().that().resideInAPackage("com.carddemo..")
                .and().areNotAnonymousClasses()
                .and().areNotLocalClasses()
                .and().doNotHaveSimpleName("package-info")
                .should().beAnnotatedWith(CobolSource.class)
                .orShould().beAnnotatedWith(CobolSources.class)
                .orShould().beAnnotatedWith(NoCobolSource.class)
                .because("ADR-0009: every class names the COBOL it implements or why it has none");
    }

    /** Every program, paragraph and copybook record named in an annotation exists in inventory.json. */
    public static ArchRule cobolNamesExistInInventory() {
        return classes().that().resideInAPackage("com.carddemo..")
                .should(new InventoryCondition())
                .allowEmptyShould(true);
    }

    /** Every public method of a {@code @Service} names its program and paragraph. */
    public static ArchRule publicServiceMethodsAreTraced() {
        return methods().that().arePublic()
                .and().areDeclaredInClassesThat().areAnnotatedWith(Service.class)
                .should().beAnnotatedWith(CobolSource.class)
                .orShould().beAnnotatedWith(CobolSources.class)
                .allowEmptyShould(true)
                .because("ADR-0009: every public service method has a method-level @CobolSource");
    }

    private static final class InventoryCondition extends ArchCondition<JavaClass> {

        InventoryCondition() {
            super("name COBOL programs, paragraphs and copybook records that exist in docs/migration/inventory.json");
        }

        @Override
        public void check(JavaClass javaClass, ConditionEvents events) {
            CobolInventory inventory = CobolInventory.load();
            Class<?> type = javaClass.reflect();
            for (CobolSource source : type.getAnnotationsByType(CobolSource.class)) {
                checkSource(inventory, source, javaClass.getName(), javaClass, events);
            }
            for (JavaMethod method : javaClass.getMethods()) {
                for (CobolSource source : method.reflect().getAnnotationsByType(CobolSource.class)) {
                    checkSource(inventory, source, method.getFullName(), javaClass, events);
                }
            }
            CobolRecord record = type.getAnnotation(CobolRecord.class);
            if (record != null && !inventory.hasRecord(record.copybook(), record.record())) {
                events.add(SimpleConditionEvent.violated(javaClass, javaClass.getName() + ": @CobolRecord "
                        + record.copybook() + " / " + record.record() + " is not in the inventory"));
            }
        }

        private static void checkSource(CobolInventory inventory, CobolSource source, String where, JavaClass owner,
                                        ConditionEvents events) {
            String program = source.program();
            String paragraph = source.paragraph();
            if (inventory.isProgram(program)) {
                if (!paragraph.isEmpty() && !inventory.hasParagraph(program, paragraph)) {
                    events.add(SimpleConditionEvent.violated(owner,
                            where + ": paragraph " + program + " " + paragraph + " is not in the inventory"));
                }
            } else if (inventory.isJob(program)) {
                if (!paragraph.isEmpty()) {
                    events.add(SimpleConditionEvent.violated(owner,
                            where + ": JCL member " + program + " has no paragraphs (" + paragraph + ")"));
                }
            } else {
                events.add(SimpleConditionEvent.violated(owner,
                        where + ": program " + program + " is not in the inventory"));
            }
        }
    }
}
