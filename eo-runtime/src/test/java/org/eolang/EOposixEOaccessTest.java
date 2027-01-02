/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOposix$EOaccessλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOaccessTest {

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void refusesPathWithNul() {
        MatcherAssert.assertThat(
            "posix.access did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("access")
                        .with(0, Literal.text("плюшка\0щи"))
                ),
                "posix.access took a NUL in 'pathname'"
            ).getMessage(),
            Matchers.startsWith("the 'pathname' attribute (плюшка")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void refusesFractionalMode() {
        MatcherAssert.assertThat(
            "posix.access did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("access")
                        .with(0, Literal.text("щи"))
                        .with(1, Literal.number(3.9))
                ),
                "posix.access took a fraction in 'mode'"
            ).getMessage(),
            Matchers.startsWith("the 'mode' attribute (3.9) must be an integer")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void tellsThatFileIsNotExecutable(@TempDir final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "posix.access did not look at the mode",
            Dataized.number(
                Phi.Φ.take("posix").take("access")
                    .with(0, Literal.text(Files.createFile(temp.resolve("щи")).toString()))
                    .with(1, Literal.number(1))
            ),
            Matchers.equalTo(-1.0)
        );
    }
}
