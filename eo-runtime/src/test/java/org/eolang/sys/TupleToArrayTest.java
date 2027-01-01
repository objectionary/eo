/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.sys;

import org.eolang.ExFailure;
import org.eolang.Literal;
import org.eolang.Phi;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Test case for {@link TupleToArray}.
 *
 * @since 0.57
 */
final class TupleToArrayTest {

    @ParameterizedTest
    @ValueSource(doubles = {-1.0, 2.7, Double.POSITIVE_INFINITY, Double.NaN})
    void refusesLengthThatNoArrayCanHave(final double length) {
        MatcherAssert.assertThat(
            "the wrong length of the tuple must be explained, but it wasnt",
            Assertions.assertThrows(
                ExFailure.class,
                () -> new TupleToArray(TupleToArrayTest.withLength(length)).get(),
                "a tuple of such a length must be refused"
            ).getMessage(),
            Matchers.containsString("finite non-negative integer")
        );
    }

    private static Phi withLength(final double length) {
        return Phi.Φ.take("tuple").with(2, Literal.number(length));
    }
}
