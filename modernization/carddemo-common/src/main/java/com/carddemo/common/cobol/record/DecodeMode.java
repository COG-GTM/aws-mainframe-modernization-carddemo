package com.carddemo.common.cobol.record;

import com.carddemo.common.traceability.NoCobolSource;

/**
 * {@link #STRICT} rejects a field whose bytes are not valid for its picture (L5, L21: abend, don't skip);
 * {@link #LENIENT} keeps such a field as {@link RawBytes}, as a COBOL program that never tests {@code IS NUMERIC}
 * would carry it through (e.g. the all-LOW-VALUES {@code DALYTRAN.PS.INIT}).
 */
@NoCobolSource(reason = "Codec option")
public enum DecodeMode { STRICT, LENIENT }
