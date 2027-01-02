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
 * Tests for {@link EObytes$EOorλ}.
 *
 * @since 0.78.0
 */
final class EObytesEOorTest {

    @Test
    void refusesBytesOfAnotherLength() {
        MatcherAssert.assertThat(
            "Bytes of another length were not refused with both lengths",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EObytes$EOorλ.lambda(
                    Literal.bytes(new byte[] {1, 2, 3})
                        .take("or")
                        .with(0, Literal.bytes(new byte[] {4, 5}))
                )
            ).getMessage(),
            Matchers.equalTo("bytes.or requires operands of the same length, got 3 and 2")
        );
    }
}
