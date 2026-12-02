package com.carddemo.common.traceability;

import java.lang.annotation.Documented;
import java.lang.annotation.ElementType;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;

/** Marks infrastructure code with no COBOL counterpart (ADR-0009); the reason is required. */
@Documented
@Retention(RetentionPolicy.RUNTIME)
@Target(ElementType.TYPE)
@NoCobolSource(reason = "Traceability annotation")
public @interface NoCobolSource {
    String reason();
}
