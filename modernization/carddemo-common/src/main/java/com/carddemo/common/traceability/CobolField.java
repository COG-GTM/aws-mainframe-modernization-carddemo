package com.carddemo.common.traceability;

import java.lang.annotation.Documented;
import java.lang.annotation.ElementType;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;

/** Names the copybook field a Java field or record component maps (ADR-0009), e.g. ACCT-CURR-BAL. */
@Documented
@Retention(RetentionPolicy.RUNTIME)
@Target({ElementType.FIELD, ElementType.RECORD_COMPONENT, ElementType.METHOD})
@NoCobolSource(reason = "Traceability annotation")
public @interface CobolField {
    String value();
}
