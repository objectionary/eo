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
 * Test case for {@link EOposix$EOunlinkλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOunlinkTest {

    @Test
    void refusesPathWithNul() {
        MatcherAssert.assertThat(
            "posix.unlink did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("unlink")
                        .with(0, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "posix.unlink took a NUL in 'pathname'"
            ).getMessage(),
            Matchers.startsWith("the 'pathname' attribute (плюшка")
        );
    }
}
