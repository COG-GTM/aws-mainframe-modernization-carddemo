package com.carddemo.common.traceability;

import java.lang.annotation.Documented;
import java.lang.annotation.ElementType;
import java.lang.annotation.Repeatable;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;

/**
 * Names the COBOL program (and paragraph) a class or method implements (ADR-0009). Names must exist in
 * {@code docs/migration/inventory.json}; the per-module ArchUnit test fails the build otherwise.
 */
@Documented
@Retention(RetentionPolicy.RUNTIME)
@Target({ElementType.TYPE, ElementType.METHOD})
@Repeatable(CobolSources.class)
@NoCobolSource(reason = "Traceability annotation")
public @interface CobolSource {

    /** COBOL program (e.g. {@code CBACT04C}) or JCL member. */
    String program();

    /** Paragraph within the program (e.g. {@code 1300-COMPUTE-INTEREST}); empty for the program as a whole. */
    String paragraph() default "";

    /** Optional free-text note on how the Java maps to the COBOL. */
    String note() default "";
}
