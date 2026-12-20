/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

package org.eolang;

import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

/**
 * Tests the sine of a number through its EO interface.
 *
 * @since 0.64.0
 */
final class SineTest {

    @ParameterizedTest
    @CsvSource({
        "0.5,0x1.eaee8744b05fp-2",
        "1.5,0x1.feb7a9b2c6d8bp-1",
        "-0.0,-0x0.0p0",
    })
    void takesTheSelectedBranchWithoutEvaluatingTheTerminator(
        final double angle, final double expected
    ) {
        MatcherAssert.assertThat(
            "sine didnt preserve the bits of the selected branch",
            Double.doubleToRawLongBits(new Dataized(new Data.ToPhi(angle).take("sine")).asNumber()),
            Matchers.equalTo(Double.doubleToRawLongBits(expected))
        );
    }
}
