/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOwin32$EOstat64λ}.
 *
 * @since 0.77.0
 */
final class EOwin32EOstat64Test {

    @Test
    @DisabledOnOs({OS.MAC, OS.LINUX})
    void reportsSizeOfFile(@TempDir final Path temp) throws IOException {
        final byte[] content = "größe".getBytes(StandardCharsets.UTF_8);
        MatcherAssert.assertThat(
            "The size is not the number of bytes in the file",
            Dataized.number(
                Phi.Φ.take("win32").take("stat64")
                    .with(0, Literal.text(Files.write(temp.resolve("щи"), content).toString()))
                    .take("size")
            ),
            Matchers.equalTo((double) content.length)
        );
    }

    @Test
    void refusesPathWithNul() {
        MatcherAssert.assertThat(
            "win32.stat64 did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("stat64")
                        .with(0, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "win32.stat64 took a NUL in 'pathname'"
            ).getMessage(),
            Matchers.startsWith("the 'pathname' attribute (плюшка")
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void tellsWhyItFailed(@TempDir final Path temp) {
        MatcherAssert.assertThat(
            "win32.stat64 did not say why it failed",
            Dataized.text(
                new Calls("win32").phi(
                    "stat64", Literal.text(temp.resolve("плюшка").toString())
                ).take("message")
            ),
            Matchers.containsString("No such file")
        );
    }
}
