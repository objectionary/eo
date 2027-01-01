/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.file.Path;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOposix$EOopendirλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOopendirTest {

    @Test
    void refusesPathWithNul() {
        MatcherAssert.assertThat(
            "posix.opendir did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("opendir")
                        .with(0, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "posix.opendir took a NUL in 'pathname'"
            ).getMessage(),
            Matchers.startsWith("the 'pathname' attribute (плюшка")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void givesCodeOfFailure(@TempDir final Path temp) {
        MatcherAssert.assertThat(
            "A directory that does not exist was opened",
            Dataized.number(
                new Calls("posix").phi(
                    "opendir", Literal.text(temp.resolve("плюшка").toString())
                ).take("code")
            ),
            Matchers.equalTo(-1.0)
        );
    }
}
