-- s3.4: how the sample files held what a column cannot (copybook-to-schema rule F/T/D/M source forms), so the
-- data-loader unloader (REPRO FILEIN VSAM -> FILEOUT sequential, TRANBKP STEP05R) writes the loaded datasets back
-- byte for byte. Written by the data-loader with the rows it loads; read by its --unload. No service reads it.
-- record_key '*' is the dataset default; a row for one record (its VSAM key, or record_seq for raw datasets)
-- overrides it. item: a copybook field key, LINE-LENGTH or LINE-END (ASCII line framing), or PLACEHOLDER-RECORDS.
-- form: SPACES, LOW-VALUES, ZEROS (the field's bytes), =<text> or X<hex of its characters> (the field's text),
-- ENCODED (as RecordCodec
-- encodes the column), a line length, or LF / CRLF / NONE. A field form applies only while its column is NULL
-- (text, date) or zero (number, money); fields with no column (FILLER) always take it.
CREATE TABLE load_source_form (
    dataset              VARCHAR(44)   COLLATE "C" NOT NULL,
    record_key           VARCHAR(64)   COLLATE "C" NOT NULL,
    item                 VARCHAR(64)   COLLATE "C" NOT NULL,
    form                 TEXT          NOT NULL,
    CONSTRAINT load_source_form_pk PRIMARY KEY (dataset, record_key, item)
);
