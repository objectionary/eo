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
 * Test case for {@link EOposix$EOsymlinkλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOsymlinkTest {

    @Test
    void refusesTargetWithNul() {
        MatcherAssert.assertThat(
            "posix.symlink did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("symlink")
                        .with(0, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "posix.symlink took a NUL in 'target'"
            ).getMessage(),
            Matchers.startsWith("the 'target' attribute (плюшка")
        );
    }

    @Test
    void refusesPathWithNul() {
        MatcherAssert.assertThat(
            "posix.symlink did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("symlink")
                        .with(0, Literal.text("борщ"))
                        .with(1, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "posix.symlink took a NUL in 'linkpath'"
            ).getMessage(),
            Matchers.startsWith("the 'linkpath' attribute (плюшка")
        );
    }
}
