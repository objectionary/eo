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
 * Test case for {@link EOwin32$EOacceptλ}.
 *
 * @since 0.78.0
 */
final class EOwin32EOacceptTest {

    @Test
    void refusesFractionalSocket() {
        MatcherAssert.assertThat(
            "win32.accept did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("accept")
                        .with(0, Literal.number(2.5))
                ),
                "win32.accept took a fraction in 'descriptor'"
            ).getMessage(),
            Matchers.startsWith("the socket of accept (2.5) must be an integer")
        );
    }
}
