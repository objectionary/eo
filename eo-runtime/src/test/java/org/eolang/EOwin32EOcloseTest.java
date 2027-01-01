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
 * Test case for {@link EOwin32$EOcloseλ}.
 *
 * @since 0.78.0
 */
final class EOwin32EOcloseTest {

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void letsFileBeDeleted(@TempDir final Path temp) throws IOException {
        final Path path = Files.createFile(temp.resolve("щи"));
        final Calls calls = new Calls("win32");
        calls.must("close", calls.opened(path, 0));
        MatcherAssert.assertThat(
            "The file is still open, so it can not be deleted",
            Files.deleteIfExists(path),
            Matchers.is(true)
        );
    }
}
