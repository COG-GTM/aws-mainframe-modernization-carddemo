-- s3.4: how the sample files held what a column cannot (copybook-to-schema rule F/T/D/M source forms), so the
-- data-loader unloader (REPRO FILEIN VSAM -> FILEOUT sequential, TRANBKP STEP05R) writes the loaded datasets back
-- byte for byte. Written by the data-loader with the rows it loads; read by its --unload. No service reads it.
-- record_key '*' is the dataset default; '=' + a record's key (its VSAM key, or record_seq for raw datasets)
-- overrides it. item: a copybook field key, LINE-LENGTH or LINE-END (ASCII line framing), PLACEHOLDER-RECORDS or
-- SOURCE-FORMAT. form: SPACES, LOW-VALUES, ZEROS (the field's bytes), =<text> (the field's text) or X<hex of its raw
-- bytes>, ENCODED (as RecordCodec encodes the column; for LINE-END, LF), a line length, CRLF / NONE, or EBCDIC /
-- ASCII. A field form applies to a NULL or zero column only if uniform (spaces, LOW-VALUES, zeros), otherwise only
-- while it loads as the stored value; fields with no column (FILLER) always take it.
CREATE TABLE load_source_form (
    dataset              VARCHAR(44)   COLLATE "C" NOT NULL,
    record_key           VARCHAR(64)   COLLATE "C" NOT NULL,
    item                 VARCHAR(64)   COLLATE "C" NOT NULL,
    form                 TEXT          NOT NULL,
    CONSTRAINT load_source_form_pk PRIMARY KEY (dataset, record_key, item)
);
