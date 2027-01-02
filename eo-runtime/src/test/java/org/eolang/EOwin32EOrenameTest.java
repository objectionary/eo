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
 * Test case for {@link EOwin32$EOrenameλ}.
 *
 * @since 0.77.0
 */
final class EOwin32EOrenameTest {

    @Test
    void refusesSourceWithNul() {
        MatcherAssert.assertThat(
            "win32.rename did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("rename")
                        .with(0, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "win32.rename took a NUL in 'from'"
            ).getMessage(),
            Matchers.startsWith("the 'from' attribute (плюшка")
        );
    }

    @Test
    void refusesTargetWithNul() {
        MatcherAssert.assertThat(
            "win32.rename did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("rename")
                        .with(0, Literal.text("борщ"))
                        .with(1, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "win32.rename took a NUL in 'to'"
            ).getMessage(),
            Matchers.startsWith("the 'to' attribute (плюшка")
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void movesFile(@TempDir final Path temp) throws IOException {
        final Path target = temp.resolve("борщ");
        new Calls("win32").phi(
            "rename",
            Literal.text(Files.write(temp.resolve("щи"), new byte[] {7}).toString()),
            Literal.text(target.toString())
        ).take("called");
        MatcherAssert.assertThat(
            "The content of the file is not at the new place",
            Files.readAllBytes(target),
            Matchers.equalTo(new byte[] {7})
        );
    }
}
