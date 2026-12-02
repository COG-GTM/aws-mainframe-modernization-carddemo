package com.carddemo.common.cobol;

import com.carddemo.common.traceability.NoCobolSource;
import java.nio.ByteBuffer;
import java.nio.CharBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.Charset;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;

/**
 * Code page of a record's DISPLAY bytes. {@link #EBCDIC} is IBM-037 (the z/OS files in app/data/EBCDIC);
 * {@link #ASCII} reads app/data/ASCII as ISO-8859-1 so every byte value round-trips. Packed and binary fields are
 * never converted (L5).
 */
@NoCobolSource(reason = "Character set of the z/OS (cp037) and GnuCOBOL (ASCII) data files")
public enum CodePage {
    EBCDIC(Charset.forName("IBM037")),
    ASCII(StandardCharsets.ISO_8859_1);

    private final Charset charset;

    CodePage(Charset charset) {
        this.charset = charset;
    }

    public Charset charset() {
        return charset;
    }

    public String decode(byte[] bytes, int offset, int length) {
        return new String(bytes, offset, length, charset);
    }

    /** Encodes one byte per character; characters outside the code page are rejected, never replaced. */
    public byte[] encode(String text) {
        try {
            ByteBuffer out = charset.newEncoder()
                    .onMalformedInput(CodingErrorAction.REPORT)
                    .onUnmappableCharacter(CodingErrorAction.REPORT)
                    .encode(CharBuffer.wrap(text));
            byte[] bytes = new byte[out.remaining()];
            out.get(bytes);
            if (bytes.length != text.length()) {
                throw new IllegalArgumentException("not single-byte in " + this + ": " + text);
            }
            return bytes;
        } catch (CharacterCodingException e) {
            throw new IllegalArgumentException("text not representable in " + this + ": " + text, e);
        }
    }

    public byte space() {
        return encode(" ")[0];
    }
}
