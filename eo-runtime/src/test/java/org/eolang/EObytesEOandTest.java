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
 * Tests for {@link EObytes$EOandλ}.
 *
 * @since 0.78.0
 */
final class EObytesEOandTest {

    @Test
    void refusesBytesOfAnotherLength() {
        MatcherAssert.assertThat(
            "Bytes of another length were not refused with both lengths",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EObytes$EOandλ.lambda(
                    Literal.bytes(new byte[] {1, 2, 3})
                        .take("and")
                        .with(0, Literal.bytes(new byte[] {4, 5}))
                )
            ).getMessage(),
            Matchers.equalTo("bytes.and requires operands of the same length, got 3 and 2")
        );
    }
}
