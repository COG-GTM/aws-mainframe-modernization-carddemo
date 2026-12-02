package com.carddemo.dataloader;

import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.NoCobolSource;

/** The two copies of the sample data: {@code app/data/EBCDIC} (RECFM=F, code page 037) and {@code app/data/ASCII}. */
@NoCobolSource(reason = "sample data directory and code page")
public enum SourceFormat {
    EBCDIC("EBCDIC", CodePage.EBCDIC),
    ASCII("ASCII", CodePage.ASCII);

    private final String directory;
    private final CodePage codePage;

    SourceFormat(String directory, CodePage codePage) {
        this.directory = directory;
        this.codePage = codePage;
    }

    public String directory() {
        return directory;
    }

    public CodePage codePage() {
        return codePage;
    }
}
