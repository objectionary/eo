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
 * Tests for {@link EObytes$EOsliceλ}.
 *
 * @since 0.23
 */
final class EObytesEOsliceTest {

    @Test
    void tellsWhyItCannotSlice() {
        MatcherAssert.assertThat(
            "The fallback was not told what is wrong with the range",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    EObytes$EOsliceλ.lambda(EObytesEOsliceTest.slice(4.0, 2.0))
                )
            ).getMessage(),
            Matchers.equalTo("cannot slice '2' bytes from offset '4' of bytes of size 5")
        );
    }

    @Test
    void blamesStartThatExceedsIntRange() {
        MatcherAssert.assertThat(
            "The start that does not fit into an integer was not blamed",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EObytes$EOsliceλ.lambda(EObytesEOsliceTest.slice(3.0e9, 1.0))
            ).getMessage(),
            Matchers.equalTo("the 'start' attribute (3.0E9) must fit into int range")
        );
    }

    @Test
    void blamesNegativeLength() {
        MatcherAssert.assertThat(
            "The negative length was not blamed",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EObytes$EOsliceλ.lambda(EObytesEOsliceTest.slice(2.0, -5.0))
            ).getMessage(),
            Matchers.equalTo("the 'len' attribute (-5) must be greater or equal to zero")
        );
    }

    private static Phi slice(final double start, final double len) {
        return Literal.bytes(new byte[] {1, 2, 3, 4, 5})
            .take("slice")
            .with(0, Literal.number(start))
            .with(0, Literal.number(len))
            .with(0, PhTerminator.ORIGINAL);
    }
}
