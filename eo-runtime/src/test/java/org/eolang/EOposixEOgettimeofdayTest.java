/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.Collection;
import java.util.HashSet;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;

/**
 * Test case for {@link EOposix$EOgettimeofdayλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOgettimeofdayTest {

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void reportsSecondsOfWallClock() {
        MatcherAssert.assertThat(
            "The seconds are far from the ones of the clock of Java",
            Dataized.number(Phi.Φ.take("posix").take("gettimeofday").take("seconds")),
            Matchers.closeTo(System.currentTimeMillis() / 1000.0, 5.0)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void reportsLessThanOneSecondOfMicros() {
        MatcherAssert.assertThat(
            "The microseconds are not a part of one second",
            Dataized.number(Phi.Φ.take("posix").take("gettimeofday").take("micros")),
            Matchers.allOf(Matchers.greaterThanOrEqualTo(0.0), Matchers.lessThan(1_000_000.0))
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void readsClockOnceForWholeAnswer() {
        final Phi answer = Phi.Φ.take("posix").take("gettimeofday").take("called");
        final Collection<Number> micros = new HashSet<>(1);
        for (int read = 0; read < 16; ++read) {
            micros.add(Dataized.number(answer.take("micros")));
        }
        MatcherAssert.assertThat(
            "One answer has the microseconds of many readings of the clock",
            micros,
            Matchers.hasSize(1)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void reportsSuccess() {
        MatcherAssert.assertThat(
            "The clock was read, but the code is not zero",
            Dataized.number(new Calls("posix").phi("gettimeofday").take("code")),
            Matchers.equalTo(0.0)
        );
    }
}
