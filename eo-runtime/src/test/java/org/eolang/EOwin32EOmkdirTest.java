/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.file.Files;
import java.nio.file.Path;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOwin32$EOmkdirλ}.
 *
 * @since 0.77.0
 */
final class EOwin32EOmkdirTest {

    @Test
    void refusesPathWithNul() {
        MatcherAssert.assertThat(
            "win32.mkdir did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("mkdir")
                        .with(0, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "win32.mkdir took a NUL in 'pathname'"
            ).getMessage(),
            Matchers.startsWith("the 'pathname' attribute (плюшка")
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void createsDirectory(@TempDir final Path temp) {
        final Path path = temp.resolve("Ж日本");
        new Calls("win32").phi("mkdir", Literal.text(path.toString())).take("called");
        MatcherAssert.assertThat(
            "win32.mkdir did not create the directory",
            Files.isDirectory(path),
            Matchers.is(true)
        );
    }
}
