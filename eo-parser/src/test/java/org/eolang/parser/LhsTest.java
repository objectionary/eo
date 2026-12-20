/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.parser;

import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;

/**
 * Test case for {@link Lhs}.
 *
 * @since 0.75.0
 */
final class LhsTest {

    @Test
    void leavesTheChainAvailableAfterCheckingOpenness() {
        final Lhs lhs = new Lhs(new Span("item.price", 1));
        final Tokens reader = lhs.tokens(-1);
        reader.readValue();
        lhs.bare();
        MatcherAssert.assertThat(
            "checking openness consumes the chain before the emitter can read it",
            reader.readChain(), Matchers.hasSize(1)
        );
    }
}
