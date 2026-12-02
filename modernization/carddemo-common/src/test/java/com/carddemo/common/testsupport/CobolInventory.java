package com.carddemo.common.testsupport;

import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Set;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

/** Program, paragraph, JCL, Assembler and copybook names from {@code docs/migration/inventory.json} (s1.1). */
public final class CobolInventory {

    private static CobolInventory instance;

    private final Map<String, Set<String>> paragraphsByProgram = new HashMap<>();
    private final Set<String> jobs = new HashSet<>();
    private final Set<String> assembler = new HashSet<>();
    private final Map<String, Set<String>> recordsByCopybook = new HashMap<>();

    private CobolInventory(JsonNode root) {
        for (JsonNode program : root.get("programs")) {
            Set<String> paragraphs = new HashSet<>();
            program.path("paragraphs").forEach(p -> paragraphs.add(p.asString()));
            paragraphsByProgram.put(program.get("name").asString(), paragraphs);
        }
        root.path("jobs").forEach(j -> jobs.add(j.get("name").asString()));
        root.path("assembler").forEach(a -> assembler.add(a.get("name").asString()));
        for (JsonNode copybook : root.path("copybooks")) {
            Set<String> records = new HashSet<>();
            copybook.path("records").forEach(r -> records.add(r.get("name").asString()));
            recordsByCopybook.put(copybook.get("name").asString(), records);
        }
    }

    public static synchronized CobolInventory load() {
        if (instance == null) {
            JsonNode root = JsonMapper.builder().build()
                    .readTree(CarddemoPaths.find("docs/migration/inventory.json").toFile());
            instance = new CobolInventory(root);
        }
        return instance;
    }

    public boolean isProgram(String name) {
        return paragraphsByProgram.containsKey(name);
    }

    public boolean isJob(String name) {
        return jobs.contains(name);
    }

    /** Assembler modules (e.g. COBDATFT); like JCL members they have no paragraphs. */
    public boolean isAssembler(String name) {
        return assembler.contains(name);
    }

    public boolean hasParagraph(String program, String paragraph) {
        return paragraphsByProgram.getOrDefault(program, Set.of()).contains(paragraph);
    }

    public boolean hasRecord(String copybook, String record) {
        return recordsByCopybook.getOrDefault(copybook, Set.of()).contains(record);
    }
}
