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
 * Tests for {@link EOchunk$EOsizeλ}.
 *
 * @since 0.51
 */
final class EOchunkEOsizeTest {

    @Test
    void blamesNegativeIdentifier() {
        MatcherAssert.assertThat(
            "The negative identifier of the chunk was not blamed",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EOchunk$EOsizeλ.lambda(
                    Phi.Φ.take("chunk").with(0, Literal.number(-42)).take("size")
                )
            ).getMessage(),
            Matchers.equalTo("the 'id' attribute (-42) must be greater or equal to zero")
        );
    }
}
