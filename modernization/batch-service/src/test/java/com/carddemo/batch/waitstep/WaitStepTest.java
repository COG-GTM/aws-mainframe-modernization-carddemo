package com.carddemo.batch.waitstep;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.batch.framework.BatchAbendException;
import java.nio.charset.StandardCharsets;
import org.junit.jupiter.api.Test;

class WaitStepTest {

    @Test
    void sysinColumnsOneToEightAreHundredthsOfASecond() {
        assertThat(WaitStepJobConfiguration.centiseconds("00003600\n".getBytes(StandardCharsets.ISO_8859_1)))
                .isEqualTo(3600);
        assertThat(WaitStepJobConfiguration.centiseconds("00000020 rest of card".getBytes(StandardCharsets.ISO_8859_1)))
                .isEqualTo(20);
    }

    @Test
    void aSysinThatIsNotEightDigitsAbends() {
        assertThatThrownBy(() -> WaitStepJobConfiguration.centiseconds("36".getBytes(StandardCharsets.ISO_8859_1)))
                .isInstanceOf(BatchAbendException.class);
        assertThatThrownBy(() -> WaitStepJobConfiguration.centiseconds("0000X600".getBytes(StandardCharsets.ISO_8859_1)))
                .isInstanceOf(BatchAbendException.class);
    }
}
