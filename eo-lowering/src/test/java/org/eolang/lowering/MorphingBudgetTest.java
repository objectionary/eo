/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import java.io.IOException;
import java.util.ArrayList;
import java.util.Collection;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Tests of {@link MorphingBudget}.
 *
 * @since 0.69.0
 */
final class MorphingBudgetTest {

    @Test
    void retriesWithoutLoopsAnEntryOutOfItsFirings() throws IOException {
        final Collection<String> attempts = new ArrayList<>(2);
        new MorphingBudget(470, 3, "Φ.orbit", true).exec(
            (loops, firings) -> {
                attempts.add(String.format("%d/%d", loops, firings));
                if (loops == 3) {
                    throw new SpentException("The first morph ran out of firings");
                }
            }
        );
        MatcherAssert.assertThat(
            "the retry must cut every loop and fire without a limit, but it doesnt",
            attempts,
            Matchers.contains("3/470", "0/0")
        );
    }

    @Test
    void neverRetriesAnEntryOutOfItsTime() {
        final Collection<Integer> attempts = new ArrayList<>(1);
        Assertions.assertThrows(
            KilledException.class,
            () -> new MorphingBudget(530, 5, "Φ.tardy", true).exec(
                (loops, firings) -> {
                    attempts.add(loops);
                    throw new KilledException("The first morph ran out of time");
                }
            ),
            "a morph out of its time must fail, but it doesnt"
        );
        MatcherAssert.assertThat(
            "the clock must not choose the limit of loops, but it does",
            attempts,
            Matchers.contains(5)
        );
    }

    @Test
    void keepsTheFirstSuccessfulAttempt() throws IOException {
        final Collection<Integer> attempts = new ArrayList<>(1);
        new MorphingBudget(710, 4, "Φ.kept", true).exec(
            (loops, firings) -> attempts.add(loops)
        );
        MatcherAssert.assertThat(
            "a successful morph was repeated",
            attempts,
            Matchers.contains(4)
        );
    }

    @Test
    void capsNoFiringsOfAnEntryOfUnknownType() throws IOException {
        final Collection<Integer> attempts = new ArrayList<>(1);
        new MorphingBudget(130, 4, "Φ.unknown", false).exec(
            (loops, firings) -> attempts.add(firings)
        );
        MatcherAssert.assertThat(
            "an unknown result type limited the firings of the only attempt",
            attempts,
            Matchers.contains(0)
        );
    }
}
