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
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOwin32$EOunlinkλ}.
 *
 * @since 0.77.0
 */
final class EOwin32EOunlinkTest {

    @Test
    void refusesPathWithNul() {
        MatcherAssert.assertThat(
            "win32.unlink did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("unlink")
                        .with(0, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "win32.unlink took a NUL in 'pathname'"
            ).getMessage(),
            Matchers.startsWith("the 'pathname' attribute (плюшка")
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void removesFile(@TempDir final Path temp) throws IOException {
        final Path path = Files.createFile(temp.resolve("щи"));
        new Calls("win32").phi("unlink", Literal.text(path.toString())).take("called");
        MatcherAssert.assertThat(
            "win32.unlink did not remove the file",
            Files.exists(path),
            Matchers.is(false)
        );
    }
}
