/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;

/**
 * Test case for {@link EOwin32$EOftime64_sλ}.
 *
 * @since 0.78.0
 */
final class EOwin32EOftime64sTest {

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void reportsSecondsOfWallClock() {
        MatcherAssert.assertThat(
            "The seconds are far from the ones of the clock of Java",
            Dataized.number(new Calls("win32").phi("ftime64-s").take("seconds")),
            Matchers.closeTo(System.currentTimeMillis() / 1000.0, 5.0)
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void reportsMicrosOfWholeMilliseconds() {
        final Calls calls = new Calls("win32");
        double micros = 0.0;
        while (micros == 0.0) {
            micros = Dataized.number(calls.phi("ftime64-s").take("micros"));
        }
        MatcherAssert.assertThat(
            "The microseconds are not one or more milliseconds of one second",
            micros,
            Matchers.allOf(Matchers.greaterThanOrEqualTo(1000.0), Matchers.lessThan(1_000_000.0))
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void reportsSuccess() {
        MatcherAssert.assertThat(
            "The clock was read, but the code is not zero",
            Dataized.number(new Calls("win32").phi("ftime64-s").take("code")),
            Matchers.equalTo(0.0)
        );
    }
}
