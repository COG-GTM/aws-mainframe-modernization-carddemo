# Stream functional requirements documents (FRD)

Functional requirements documents for CardDemo batch streams and online (CICS) transaction streams, written to support migration planning.

| File | What it is |
|------|------------|
| [`frd-template.html`](frd-template.html) | Blank template with placeholders and guidance |
| [`POSTTRAN-frd.html`](POSTTRAN-frd.html) | Filled-in example: daily transaction posting cycle (`app/jcl/POSTTRAN.jcl`, `app/cbl/CBTRN02C.cbl`) |
| [`INTCALC-frd.html`](INTCALC-frd.html) | Monthly interest calculation cycle (`app/jcl/INTCALC.jcl`, `app/cbl/CBACT04C.cbl`, `app/jcl/COMBTRAN.jcl`, Control-M `MONTHLY-InterestCalculation`) |

Each file is a single self-contained HTML page (inline CSS and SVG, no external libraries). Open it in a browser from a clone, or download the raw file from GitHub.

## Writing a new FRD

1. Copy `frd-template.html` to `docs/<STREAM>-frd.html`, for example `docs/COTRN02C-frd.html`.
2. Set the stream type on the `<body>` tag: `data-stream="batch"` or `data-stream="online"`. Sections that only apply to the other type are hidden. You can also switch with the radio buttons at the top of the page while editing.
3. Replace every yellow `[placeholder]`. Guidance boxes explain what each section needs; untick **Show guidance** to preview the page without them, then delete them before review.
4. Keep every dependency table (VSAM, Db2, IMS, MQ, copybooks, utilities, other applications). If the stream does not use one, write "None" so reviewers can see it was checked.
5. Trace each functional requirement and business rule to the program paragraph it comes from, and record the commit you analyzed in **Document control**.
6. Mark facts that are not in the repository as **TBD** and list them under open questions, rather than guessing.

## Sections

**Core:** document control, stream identity, purpose and scope, flow diagram (job chain for batch, transaction and program chain for CICS), dependencies, screens (online only), functional requirements, business rules.

**Migration:** data and record layouts, error handling and restart, scheduling and SLAs, non-functional requirements, target-state mapping, parity test plan, cutover and rollback, known defects and open questions, traceability matrix, glossary, sign-off.
