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
 * Tests for {@link EOchunk$EOwriteλ}.
 *
 * @since 0.51
 */
final class EOchunkEOwriteTest {

    @Test
    void blamesNegativeIdentifier() {
        MatcherAssert.assertThat(
            "The negative identifier of the chunk was not blamed",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EOchunk$EOwriteλ.lambda(EOchunkEOwriteTest.write(-42, 0))
            ).getMessage(),
            Matchers.equalTo("the 'id' attribute (-42) must be greater or equal to zero")
        );
    }

    @Test
    void blamesNegativeOffset() {
        MatcherAssert.assertThat(
            "The negative offset was not blamed",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EOchunk$EOwriteλ.lambda(EOchunkEOwriteTest.write(0, -3))
            ).getMessage(),
            Matchers.equalTo("the 'offset' attribute (-3) must be greater or equal to zero")
        );
    }

    private static Phi write(final int identifier, final int offset) {
        return Phi.Φ.take("chunk")
            .with(0, Literal.number(identifier))
            .take("write")
            .with(0, Literal.number(offset))
            .with(0, Literal.text("größe"));
    }
}
