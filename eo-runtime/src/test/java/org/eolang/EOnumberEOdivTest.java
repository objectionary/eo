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
 * Tests for {@link EOnumber$EOdivλ}.
 *
 * @since 0.78.0
 */
final class EOnumberEOdivTest {

    @Test
    void blamesArgumentThatIsNoNumber() {
        MatcherAssert.assertThat(
            "The argument that is not a number was not blamed",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EOnumber$EOdivλ.lambda(
                    Literal.number(7.5).take("div").with(0, Literal.text("größe"))
                )
            ).getMessage(),
            Matchers.equalTo("the 'b' attribute must be a number")
        );
    }
}
