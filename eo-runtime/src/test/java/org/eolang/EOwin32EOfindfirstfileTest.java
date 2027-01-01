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
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOwin32$EOfind_first_fileλ}.
 *
 * @since 0.77.0
 */
final class EOwin32EOfindfirstfileTest {

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void leavesNameEmptyWhenSearchFails(@TempDir final Path temp) {
        MatcherAssert.assertThat(
            "A search that failed has a name",
            Dataized.text(
                Phi.Φ.take("win32").take("find-first-file")
                    .with(0, Literal.text(String.format("%s\\плюшка\\*", temp)))
                    .take("name")
            ),
            Matchers.emptyString()
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void leavesMessageEmptyWhenSearchWorks(@TempDir final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "A search that worked has a message",
            Dataized.text(
                Phi.Φ.take("win32").take("find-first-file")
                    .with(0, Literal.text(Files.createFile(temp.resolve("щи")).toString()))
                    .take("message")
            ),
            Matchers.emptyString()
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void namesFileThatMatches(@TempDir final Path temp) throws IOException {
        Files.createFile(temp.resolve("Ж日本.txt"));
        final Calls calls = new Calls("win32");
        final Phi found = calls.phi(
            "find-first-file", Literal.text(String.format("%s\\*.txt", temp))
        ).take("called");
        calls.must("find-close", found.take("code"));
        MatcherAssert.assertThat(
            "The name is not the one of the only file that matches",
            Dataized.text(found.take("name")),
            Matchers.equalTo("Ж日本.txt")
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void tellsWhySearchFailed(@TempDir final Path temp) {
        MatcherAssert.assertThat(
            "The message does not have ERROR_FILE_NOT_FOUND",
            Dataized.text(
                new Calls("win32").phi(
                    "find-first-file", Literal.text(temp.resolve("плюшка").toString())
                ).take("message")
            ),
            Matchers.equalTo("Win32 error 2")
        );
    }
}
