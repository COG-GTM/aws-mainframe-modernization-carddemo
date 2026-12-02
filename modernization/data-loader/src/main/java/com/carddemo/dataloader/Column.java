package com.carddemo.dataloader;

import com.carddemo.common.traceability.NoCobolSource;

/**
 * One copybook field mapped to one column, with the conversion rule from {@code docs/migration/copybook-to-schema.md}.
 *
 * @param name   column name
 * @param field  copybook field the value comes from
 * @param rule   conversion rule
 * @param key    part of the VSAM record key (rule K for text)
 */
@NoCobolSource(reason = "copybook-to-schema column mapping")
public record Column(String name, String field, Rule rule, boolean key) {

    /** Conversion rules of copybook-to-schema.md §2 that the loader applies. */
    @NoCobolSource(reason = "copybook-to-schema conversion rule names")
    public enum Rule { TEXT, NUMBER, MONEY, DATE, PASSWORD, TIMESTAMP }

    static Column key(String name, String field, Rule rule) {
        return new Column(name, field, rule, true);
    }

    static Column of(String name, String field, Rule rule) {
        return new Column(name, field, rule, false);
    }
}
