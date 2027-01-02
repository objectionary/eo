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
 * Tests for {@link EObytes$EOrightλ}.
 *
 * @since 0.51
 */
final class EObytesEOrightTest {

    @Test
    void blamesFractionalNumberOfBits() {
        MatcherAssert.assertThat(
            "The number of bits that is not whole was not blamed",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EObytes$EOrightλ.lambda(
                    Literal.bytes(new byte[] {1, 2}).take("right").with(0, Literal.number(1.5))
                )
            ).getMessage(),
            Matchers.equalTo("the 'b' attribute (1.5) must be an integer")
        );
    }
}
