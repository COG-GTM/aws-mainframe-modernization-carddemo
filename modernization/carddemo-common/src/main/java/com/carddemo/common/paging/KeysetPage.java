package com.carddemo.common.paging;

import com.carddemo.common.traceability.CobolSource;
import com.fasterxml.jackson.annotation.JsonInclude;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * One screen of a browse, always in ascending key order. At end of file only the exhausted direction's flag is false
 * and {@code message} carries the program's text (architecture.md §9, DFHRESP(ENDFILE)).
 */
@CobolSource(program = "COTRN00C", paragraph = "PROCESS-PAGE-FORWARD")
@CobolSource(program = "COTRN00C", paragraph = "PROCESS-PAGE-BACKWARD")
@JsonInclude(JsonInclude.Include.NON_NULL)
public record KeysetPage<T>(List<T> items, boolean hasNext, boolean hasPrev, String message) {

    public KeysetPage {
        items = List.copyOf(items);
    }

    /**
     * Builds a page from rows read in browse order with {@link KeysetPageRequest#probeSize()}: FORWARD rows ascending,
     * BACKWARD rows descending (READPREV). Starting from a key implies rows exist on the other side of it.
     */
    @CobolSource(program = "COTRN00C", paragraph = "PROCESS-PAGE-FORWARD")
    @CobolSource(program = "COTRN00C", paragraph = "PROCESS-PAGE-BACKWARD")
    public static <T> KeysetPage<T> fromProbe(List<T> rowsInReadOrder, KeysetPageRequest request) {
        boolean more = rowsInReadOrder.size() > request.size();
        List<T> page = new ArrayList<>(rowsInReadOrder.subList(0, Math.min(request.size(), rowsInReadOrder.size())));
        boolean otherSide = !request.fromTop();
        if (request.direction() == KeysetDirection.BACKWARD) {
            Collections.reverse(page);
            return new KeysetPage<>(page, otherSide, more, null);
        }
        return new KeysetPage<>(page, more, otherSide, null);
    }

    public KeysetPage<T> withMessage(String text) {
        return new KeysetPage<>(items, hasNext, hasPrev, text);
    }
}
