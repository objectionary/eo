/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.file.Path;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOwin32$EOerrnoλ}.
 *
 * @since 0.78.0
 */
final class EOwin32EOerrnoTest {

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void keepsCodeOfFailure(@TempDir final Path temp) {
        final Calls calls = new Calls("win32");
        calls.number(
            "access", Literal.text(temp.resolve("плюшка").toString()), Literal.number(0)
        );
        MatcherAssert.assertThat(
            "The code is not ENOENT after a look at a file that does not exist",
            Dataized.number(calls.phi("errno")),
            Matchers.equalTo(2.0)
        );
    }
}
