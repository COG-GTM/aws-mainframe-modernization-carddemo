package com.carddemo.common.cobol.record;

import com.carddemo.common.cobol.Picture;
import com.carddemo.common.traceability.NoCobolSource;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

/**
 * An 01-level record of a copybook. A <em>view</em> is the set of REDEFINES alternatives in use: for each
 * REDEFINES family the named alternative replaces the base item; with no view the base items are used (L6: the
 * storage map always follows the view in use).
 */
@NoCobolSource(reason = "Record layout model built from copybook source")
public final class RecordLayout {

    private final CopybookItem root;
    private final Set<String> alternatives = new HashSet<>();
    private final Map<Set<String>, List<FieldLayout>> fieldsByView = new ConcurrentHashMap<>();

    RecordLayout(CopybookItem root) {
        this.root = root;
        root.layout();
        collectAlternatives(root);
    }

    private void collectAlternatives(CopybookItem item) {
        if (item.redefines() != null) {
            alternatives.add(item.name());
        }
        item.children().forEach(this::collectAlternatives);
    }

    public String name() {
        return root.name();
    }

    public int length() {
        return root.length();
    }

    public CopybookItem root() {
        return root;
    }

    /** Names of the items declared with {@code REDEFINES}. */
    public Set<String> alternatives() {
        return Set.copyOf(alternatives);
    }

    /** Elementary field occurrences of the base view, in storage order. */
    public List<FieldLayout> fields() {
        return fields(Set.of());
    }

    public List<FieldLayout> fields(Set<String> view) {
        for (String name : view) {
            if (!alternatives.contains(name)) {
                throw new IllegalArgumentException(name + " is not a REDEFINES item of " + name());
            }
        }
        return fieldsByView.computeIfAbsent(Set.copyOf(view), v -> {
            checkOneAlternativePerFamily(root, v);
            Map<String, FieldLayout> byKey = new LinkedHashMap<>();
            flatten(root, 0, "", v, byKey);
            return List.copyOf(byKey.values());
        });
    }

    public FieldLayout field(String key, Set<String> view) {
        return fields(view).stream().filter(f -> f.key().equals(key)).findFirst()
                .orElseThrow(() -> new IllegalArgumentException(key + " is not a field of " + name() + " in view " + view));
    }

    private void flatten(CopybookItem item, int base, String subscripts, Set<String> view,
                         Map<String, FieldLayout> out) {
        if (item.isElementary()) {
            int offset = base + (item == root ? 0 : item.offset());
            String key;
            if (item.isFiller()) {
                key = "FILLER@" + offset;
            } else {
                key = item.name() + subscripts;
                if (out.containsKey(key)) {
                    key = item.name() + " OF " + item.parent().name() + subscripts;
                }
            }
            out.put(key, new FieldLayout(key, item.name(), offset, item.length(), item.picture(), item.usage()));
            return;
        }
        int groupBase = base + (item == root ? 0 : item.offset());
        Set<String> replaced = new HashSet<>();
        for (CopybookItem child : item.children()) {
            if (child.redefines() != null && view.contains(child.name())) {
                replaced.add(child.redefines());
            }
        }
        for (CopybookItem child : item.children()) {
            boolean active = child.redefines() == null ? !replaced.contains(child.name()) : view.contains(child.name());
            if (!active) {
                continue;
            }
            for (int i = 0; i < child.occurs(); i++) {
                String sub = child.occurs() == 1 ? subscripts : append(subscripts, i + 1);
                int childBase = groupBase + i * child.length();
                flatten(child, childBase, sub, view, out);
            }
            String target = child.redefines() == null ? child.name() : child.redefines();
            boolean family = child.redefines() != null
                    || item.children().stream().anyMatch(c -> target.equals(c.redefines()));
            if (!family) {
                continue;
            }
            int extent = item.children().stream()
                    .filter(c -> target.equals(c.redefines()) || (c.redefines() == null && c.name().equals(target)))
                    .mapToInt(c -> c.length() * c.occurs()).max().orElse(0);
            int used = child.length() * child.occurs();
            if (used < extent) {
                // Bytes a longer REDEFINES member covers but the active one does not: kept as text so they round-trip.
                int offset = groupBase + child.offset() + used;
                String key = "FILLER@" + offset;
                out.put(key, new FieldLayout(key, "FILLER", offset, extent - used,
                        Picture.parse("X(" + (extent - used) + ")"), Usage.DISPLAY));
            }
        }
    }

    private static void checkOneAlternativePerFamily(CopybookItem item, Set<String> view) {
        Map<String, String> chosen = new LinkedHashMap<>();
        for (CopybookItem child : item.children()) {
            if (child.redefines() != null && view.contains(child.name())) {
                String other = chosen.putIfAbsent(child.redefines(), child.name());
                if (other != null) {
                    throw new IllegalArgumentException(other + " and " + child.name() + " both redefine " + child.redefines());
                }
            }
            checkOneAlternativePerFamily(child, view);
        }
    }

    private static String append(String subscripts, int index) {
        return subscripts.isEmpty() ? "(" + index + ")" : subscripts.substring(0, subscripts.length() - 1) + "," + index + ")";
    }

    @Override
    public String toString() {
        List<String> names = new ArrayList<>();
        fields().forEach(f -> names.add(f.key()));
        return name() + names;
    }
}
