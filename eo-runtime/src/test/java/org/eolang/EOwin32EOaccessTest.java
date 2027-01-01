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
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOwin32$EOaccessλ}.
 *
 * @since 0.77.0
 */
final class EOwin32EOaccessTest {

    @Test
    @DisabledOnOs({OS.LINUX, OS.MAC})
    void findsFileWithNonAsciiName(@TempDir final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "win32.access did not find a file whose name is not ASCII",
            Dataized.number(
                Phi.Φ.take("win32").take("access")
                    .with(0, Literal.text(Files.createFile(temp.resolve("Ж日本")).toString()))
                    .with(1, Literal.number(0))
            ),
            Matchers.equalTo(0.0)
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void refusesToWriteReadOnlyFile(@TempDir final Path temp) throws IOException {
        final Path path = Files.createFile(temp.resolve("борщ"));
        path.toFile().setWritable(false);
        final Phi code = new Calls("win32").number(
            "access", Literal.text(path.toString()), Literal.number(2)
        );
        path.toFile().setWritable(true);
        MatcherAssert.assertThat(
            "win32.access did not look at the mode",
            Dataized.number(code),
            Matchers.equalTo(-1.0)
        );
    }
}
