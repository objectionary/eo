/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Tests for {@link EOchunk$EOresizedλ}.
 *
 * @since 0.78.0
 */
final class EOchunkEOresizedTest {

    @Test
    void blamesNegativeIdentifier() {
        MatcherAssert.assertThat(
            "The negative identifier of the chunk was not blamed",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EOchunk$EOresizedλ.lambda(EOchunkEOresizedTest.resized(-42, 8))
            ).getMessage(),
            Matchers.equalTo("the 'id' attribute (-42) must be greater or equal to zero")
        );
    }

    @Test
    void blamesNegativeCapacity() {
        MatcherAssert.assertThat(
            "The negative capacity was not blamed",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EOchunk$EOresizedλ.lambda(EOchunkEOresizedTest.resized(0, -8))
            ).getMessage(),
            Matchers.equalTo("the 'capacity' attribute (-8) must be greater or equal to zero")
        );
    }

    private static Phi resized(final int identifier, final int capacity) {
        return Phi.Φ.take("chunk")
            .with(0, Literal.number(identifier))
            .take("resized")
            .with(0, Literal.number(capacity));
    }
}
