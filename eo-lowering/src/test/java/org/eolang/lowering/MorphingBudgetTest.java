/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import java.io.IOException;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collection;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;

/**
 * Tests of {@link MorphingBudget}.
 *
 * @since 0.69.0
 */
final class MorphingBudgetTest {

    @Test
    void retriesATimedOutEntryWithinItsBudget() throws IOException {
        final Collection<String> attempts = new ArrayList<>(2);
        new MorphingBudget(Duration.ofSeconds(9L), 3, "Φ.orbit", true).exec(
            (loops, time) -> {
                attempts.add(String.format("%d/%d", loops, time.toSeconds()));
                if (loops == 3) {
                    throw new KilledException("The first morph ran out of time");
                }
            }
        );
        MatcherAssert.assertThat(
            "the retry used the wrong loop limit or time budget",
            attempts,
            Matchers.contains("3/6", "0/3")
        );
    }

    @Test
    void keepsTheFirstSuccessfulAttempt() throws IOException {
        final Collection<Integer> attempts = new ArrayList<>(1);
        new MorphingBudget(Duration.ofSeconds(7L), 4, "Φ.kept", true).exec(
            (loops, time) -> attempts.add(loops)
        );
        MatcherAssert.assertThat(
            "a successful morph was repeated",
            attempts,
            Matchers.contains(4)
        );
    }

    @Test
    void givesAnEntryOfUnknownTypeItsEntireBudget() throws IOException {
        final Collection<Duration> attempts = new ArrayList<>(1);
        new MorphingBudget(Duration.ofSeconds(13L), 4, "Φ.unknown", false).exec(
            (loops, time) -> attempts.add(time)
        );
        MatcherAssert.assertThat(
            "an unknown result type reduced the time of the only attempt",
            attempts,
            Matchers.contains(Duration.ofSeconds(13L))
        );
    }
}
