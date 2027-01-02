/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.Random;
import java.util.concurrent.atomic.AtomicInteger;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;

/**
 * Tests for {@link Normalized}.
 *
 * @since 0.78.0
 */
final class NormalizedTest {

    @Test
    void findsDataBehindDecorators() {
        final Phi data = new PhData(new byte[] {(byte) new Random().nextInt()});
        MatcherAssert.assertThat(
            "The data behind two decorators was not found",
            Normalized.phi(NormalizedTest.decorated(data)),
            Matchers.sameInstance(data)
        );
    }

    @Test
    void givesTerminatorForObjectThatDecoratesNothing() {
        MatcherAssert.assertThat(
            "The object that decorates nothing did not end with a terminator",
            Normalized.phi(new PhBare("five")),
            Matchers.instanceOf(PhTerminator.class)
        );
    }

    @Test
    void keepsTerminator() {
        final Phi terminator = Phi.Φ.take("größe");
        MatcherAssert.assertThat(
            "The terminator was not kept",
            Normalized.phi(terminator),
            Matchers.sameInstance(terminator)
        );
    }

    @Test
    void findsTerminatorBehindAtom() {
        MatcherAssert.assertThat(
            "The terminator returned by a decorated atom was not found",
            Normalized.phi(
                NormalizedTest.decorated(
                    new PhAtom(Phi.Φ.take("größe"), new AtomicInteger())
                )
            ),
            Matchers.instanceOf(PhTerminator.class)
        );
    }

    @Test
    void findsDataBehindAtoms() {
        final Phi data = new PhData(new byte[] {(byte) new Random().nextInt()});
        MatcherAssert.assertThat(
            "The data behind an atom that returns another atom was not found",
            Normalized.phi(
                new PhAtom(new PhAtom(data, new AtomicInteger()), new AtomicInteger())
            ),
            Matchers.sameInstance(data)
        );
    }

    private static Phi decorated(final Phi phi) {
        return new PhOwner("φ", new PhOwner("φ", phi));
    }
}
