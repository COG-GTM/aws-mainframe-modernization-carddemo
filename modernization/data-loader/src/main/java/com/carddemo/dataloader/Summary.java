package com.carddemo.dataloader;

import com.carddemo.common.traceability.NoCobolSource;
import java.math.BigDecimal;
import java.util.Map;
import java.util.Set;

/**
 * What the reconciliation compares between a source file and the loaded rows.
 *
 * @param count  number of records / rows
 * @param keys   record keys
 * @param totals control totals by name
 * @param digest SHA-256 of the raw records, for datasets stored as bytes; otherwise null
 */
@NoCobolSource(reason = "reconciliation figures")
public record Summary(long count, Set<String> keys, Map<String, BigDecimal> totals, String digest) {
}
