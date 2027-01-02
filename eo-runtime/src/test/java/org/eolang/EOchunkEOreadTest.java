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
 * Tests for {@link EOchunk$EOreadλ}.
 *
 * @since 0.51
 */
final class EOchunkEOreadTest {

    @Test
    void tellsWhyItCannotRead() {
        MatcherAssert.assertThat(
            "The fallback was not told what is wrong with the range",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Heaps.INSTANCE.malloc(
                        5, id -> EOchunk$EOreadλ.lambda(EOchunkEOreadTest.read(id, 1, 7))
                    )
                )
            ).getMessage(),
            Matchers.equalTo("Can't read '7' bytes from offset '1', because only '5' are allocated")
        );
    }

    @Test
    void blamesNegativeIdentifier() {
        MatcherAssert.assertThat(
            "The negative identifier of the chunk was not blamed",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EOchunk$EOreadλ.lambda(EOchunkEOreadTest.read(-42, 0, 0))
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
                () -> EOchunk$EOreadλ.lambda(EOchunkEOreadTest.read(0, -3, 0))
            ).getMessage(),
            Matchers.equalTo("the 'offset' attribute (-3) must be greater or equal to zero")
        );
    }

    @Test
    void blamesNegativeLength() {
        MatcherAssert.assertThat(
            "The negative length was not blamed",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EOchunk$EOreadλ.lambda(EOchunkEOreadTest.read(0, 0, -1))
            ).getMessage(),
            Matchers.equalTo("the 'length' attribute (-1) must be greater or equal to zero")
        );
    }

    private static Phi read(final int identifier, final int offset, final int length) {
        return Phi.Φ.take("chunk")
            .with(0, Literal.number(identifier))
            .take("read")
            .with(0, Literal.number(offset))
            .with(0, Literal.number(length))
            .with(0, PhTerminator.ORIGINAL);
    }
}
