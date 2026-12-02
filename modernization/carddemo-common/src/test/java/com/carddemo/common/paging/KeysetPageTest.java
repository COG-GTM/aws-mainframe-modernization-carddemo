package com.carddemo.common.paging;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import java.util.List;
import org.junit.jupiter.api.Test;

class KeysetPageTest {

    @Test
    void COTRN00C_PROCESS_PAGE_FORWARD_fromTopWithMoreRows() {
        var page = KeysetPage.fromProbe(List.of("01", "02", "03"), new KeysetPageRequest("  ", null, 2));
        assertThat(page.items()).containsExactly("01", "02");
        assertThat(page.hasNext()).isTrue();
        assertThat(page.hasPrev()).isFalse();
    }

    @Test
    void COTRN00C_READNEXT_TRANSACT_FILE_endOfFileClearsOnlyTheForwardFlag() {
        var page = KeysetPage.fromProbe(List.of("05", "06"), new KeysetPageRequest("04", KeysetDirection.FORWARD, 2))
                .withMessage("You have reached the bottom of the page...");
        assertThat(page.hasNext()).isFalse();
        assertThat(page.hasPrev()).isTrue();
        assertThat(page.message()).startsWith("You have reached the bottom");
    }

    @Test
    void COTRN00C_PROCESS_PAGE_BACKWARD_returnsAscendingOrder() {
        var page = KeysetPage.fromProbe(List.of("09", "08", "07"), new KeysetPageRequest("10", KeysetDirection.BACKWARD, 2));
        assertThat(page.items()).containsExactly("08", "09");
        assertThat(page.hasPrev()).isTrue();
        assertThat(page.hasNext()).isTrue();
    }

    @Test
    void COTRN00C_STARTBR_TRANSACT_FILE_lowValuesKeyStartsFromTheTop() {
        var request = new KeysetPageRequest("\0\0\0\0", KeysetDirection.FORWARD, 2);
        assertThat(request.fromTop()).isTrue();
        assertThat(KeysetPage.fromProbe(List.of("01"), request).hasPrev()).isFalse();
    }

    @Test
    void sizeIsBounded() {
        assertThatThrownBy(() -> new KeysetPageRequest(null, null, 0)).isInstanceOf(IllegalArgumentException.class);
        assertThatThrownBy(() -> new KeysetPageRequest(null, null, 501)).isInstanceOf(IllegalArgumentException.class);
    }
}
