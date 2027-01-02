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
 * Test case for {@link EOwin32$EOlistenλ}.
 *
 * @since 0.78.0
 */
final class EOwin32EOlistenTest {

    @Test
    void refusesFractionalSocket() {
        MatcherAssert.assertThat(
            "win32.listen did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("listen")
                        .with(0, Literal.number(2.5))
                ),
                "win32.listen took a fraction in 'descriptor'"
            ).getMessage(),
            Matchers.startsWith("the socket of listen (2.5) must be an integer")
        );
    }
}
