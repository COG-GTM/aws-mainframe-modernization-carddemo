package com.carddemo.common.traceability;

import java.lang.annotation.Documented;
import java.lang.annotation.ElementType;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;

/** Names the copybook and 01-level record an entity or DTO maps (ADR-0009), e.g. CVACT01Y / ACCOUNT-RECORD. */
@Documented
@Retention(RetentionPolicy.RUNTIME)
@Target(ElementType.TYPE)
@NoCobolSource(reason = "Traceability annotation")
public @interface CobolRecord {
    String copybook();

    String record();
}
