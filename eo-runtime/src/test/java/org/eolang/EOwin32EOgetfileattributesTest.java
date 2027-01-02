/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.file.Path;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOwin32$EOget_file_attributesλ}.
 *
 * @since 0.78.0
 */
final class EOwin32EOgetfileattributesTest {

    @Test
    void refusesNul() {
        MatcherAssert.assertThat(
            "win32.get-file-attributes did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("get-file-attributes")
                        .with(0, Literal.text("плюшка\0щи"))
                ),
                "win32.get-file-attributes took a NUL in 'pathname'"
            ).getMessage(),
            Matchers.startsWith("the 'pathname' attribute (плюшка")
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void tellsDirectoryByItsBit(@TempDir final Path temp) {
        MatcherAssert.assertThat(
            "The attributes do not have FILE_ATTRIBUTE_DIRECTORY",
            (int) Dataized.number(
                new Calls("win32").phi("get-file-attributes", Literal.text(temp.toString()))
            ) & 16,
            Matchers.equalTo(16)
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void givesCodeOfFailure(@TempDir final Path temp) {
        MatcherAssert.assertThat(
            "A file that does not exist has attributes",
            Dataized.number(
                new Calls("win32").phi(
                    "get-file-attributes", Literal.text(temp.resolve("плюшка").toString())
                )
            ),
            Matchers.equalTo(-1.0)
        );
    }
}
