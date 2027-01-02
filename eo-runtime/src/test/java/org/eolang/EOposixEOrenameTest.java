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
 * Test case for {@link EOposix$EOrenameλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOrenameTest {

    @Test
    void refusesSourceWithNul() {
        MatcherAssert.assertThat(
            "posix.rename did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("rename")
                        .with(0, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "posix.rename took a NUL in 'from'"
            ).getMessage(),
            Matchers.startsWith("the 'from' attribute (плюшка")
        );
    }

    @Test
    void refusesTargetWithNul() {
        MatcherAssert.assertThat(
            "posix.rename did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("rename")
                        .with(0, Literal.text("борщ"))
                        .with(1, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "posix.rename took a NUL in 'to'"
            ).getMessage(),
            Matchers.startsWith("the 'to' attribute (плюшка")
        );
    }
}
