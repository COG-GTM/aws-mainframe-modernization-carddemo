package com.carddemo.common.cobol.record;

import com.carddemo.common.cobol.Picture;
import com.carddemo.common.traceability.NoCobolSource;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * One data description entry of a copybook (group or elementary), with its offset inside the parent occurrence and
 * the length of one occurrence. {@code OCCURS ... DEPENDING ON} is laid out at its maximum.
 */
@NoCobolSource(reason = "Data description entry model (compiler semantics)")
public final class CopybookItem {

    private final int level;
    private final String name;
    private final Picture picture;
    private final Usage usage;
    private final int occurs;
    private final String redefines;
    private final List<CopybookItem> children = new ArrayList<>();
    private CopybookItem parent;
    private int offset;
    private int length;

    CopybookItem(int level, String name, Picture picture, Usage usage, int occurs, String redefines) {
        this.level = level;
        this.name = name;
        this.picture = picture;
        this.usage = usage;
        this.occurs = occurs;
        this.redefines = redefines;
    }

    void add(CopybookItem child) {
        if (picture != null) {
            throw new IllegalArgumentException(name + " has a PIC and subordinate items");
        }
        child.parent = this;
        children.add(child);
    }

    /** Computes offsets and lengths bottom-up; REDEFINES items share the offset of the item they redefine. */
    void layout() {
        if (children.isEmpty()) {
            if (picture == null) {
                throw new IllegalArgumentException(name + " has neither PIC nor subordinate items");
            }
            length = usage.storageLength(picture);
            return;
        }
        int cursor = 0;
        int extent = 0;
        for (CopybookItem child : children) {
            child.layout();
            if (child.redefines != null) {
                CopybookItem target = sibling(child.redefines);
                if (child.length * child.occurs > target.length * target.occurs) {
                    throw new IllegalArgumentException(child.name + " is longer than " + target.name);
                }
                child.offset = target.offset;
            } else {
                child.offset = cursor;
                cursor += child.length * child.occurs;
            }
            extent = Math.max(extent, child.offset + child.length * child.occurs);
        }
        length = extent;
    }

    private CopybookItem sibling(String target) {
        return children.stream().filter(c -> c.name.equals(target) && c.redefines == null).findFirst()
                .or(() -> children.stream().filter(c -> c.name.equals(target)).findFirst())
                .orElseThrow(() -> new IllegalArgumentException("REDEFINES target " + target + " not found"));
    }

    public int level() {
        return level;
    }

    public String name() {
        return name;
    }

    public boolean isFiller() {
        return "FILLER".equals(name);
    }

    public Picture picture() {
        return picture;
    }

    public Usage usage() {
        return usage;
    }

    public int occurs() {
        return occurs;
    }

    public String redefines() {
        return redefines;
    }

    public List<CopybookItem> children() {
        return Collections.unmodifiableList(children);
    }

    public CopybookItem parent() {
        return parent;
    }

    public int offset() {
        return offset;
    }

    public int length() {
        return length;
    }

    public boolean isElementary() {
        return children.isEmpty();
    }
}
