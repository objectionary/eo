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
 * Tests for {@link EOmalloc$EOofλ}.
 *
 * @since 0.1
 */
final class EOmallocEOofTest {

    @Test
    void freesMemory() {
        final int identifier = (int) Dataized.number(
            EOmalloc$EOofλ.lambda(
                EOmallocEOofTest.allocated(8, new PhScope(chunk -> chunk.take("id")))
            )
        );
        Assertions.assertThrows(
            ExFailure.class,
            () -> Heaps.INSTANCE.size(identifier),
            "The memory was not freed after its scope"
        );
    }

    @Test
    void blamesNegativeSize() {
        MatcherAssert.assertThat(
            "The negative size was not blamed",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EOmalloc$EOofλ.lambda(
                    EOmallocEOofTest.allocated(-1, new PhScope(chunk -> chunk))
                )
            ).getMessage(),
            Matchers.equalTo("the 'size' attribute (-1) must be greater or equal to zero")
        );
    }

    private static Phi allocated(final int size, final Phi scope) {
        return Phi.Φ.take("malloc").take("of").with(0, Literal.number(size)).with(0, scope);
    }
}
