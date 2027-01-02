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
 * Test case for {@link EOwin32$EOwriteλ}.
 *
 * @since 0.78.0
 */
final class EOwin32EOwriteTest {

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void writesOnlyAsManyBytesAsAsked(@TempDir final Path temp) throws IOException {
        final Path path = Files.createFile(temp.resolve("щи"));
        final Calls calls = new Calls("win32");
        final Phi descriptor = calls.opened(path, 1);
        calls.must(
            "write", descriptor, Literal.bytes(new byte[] {9, 7, 5, 3}), Literal.number(3)
        );
        calls.must("close", descriptor);
        MatcherAssert.assertThat(
            "win32.write did not put the first three bytes into the file",
            Files.readAllBytes(path),
            Matchers.equalTo(new byte[] {9, 7, 5})
        );
    }
}
