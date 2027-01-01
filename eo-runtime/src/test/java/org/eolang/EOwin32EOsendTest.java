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
 * Test case for {@link EOwin32$EOsendλ}.
 *
 * @since 0.78.0
 */
final class EOwin32EOsendTest {

    @Test
    void refusesFractionalSocket() {
        MatcherAssert.assertThat(
            "win32.send did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("send")
                        .with(0, Literal.number(2.5))
                        .with(1, Literal.bytes(new byte[] {7, 8}))
                        .with(2, Literal.number(1))
                ),
                "win32.send took a fraction in 'descriptor'"
            ).getMessage(),
            Matchers.startsWith("the socket of send (2.5) must be an integer")
        );
    }
}
