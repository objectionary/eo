/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermissions;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOposix$EOmkdirλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOmkdirTest {

    @Test
    void refusesPathWithNul() {
        MatcherAssert.assertThat(
            "posix.mkdir did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("mkdir")
                        .with(0, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "posix.mkdir took a NUL in 'pathname'"
            ).getMessage(),
            Matchers.startsWith("the 'pathname' attribute (плюшка")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void givesPermissionsToDirectory(@TempDir final Path temp) throws IOException {
        final Path path = temp.resolve("борщ");
        Dataized.number(
            Phi.Φ.take("posix").take("mkdir")
                .with(0, Literal.text(path.toString()))
                .with(1, Literal.number(448))
                .take("code")
        );
        MatcherAssert.assertThat(
            "posix.mkdir did not give the directory the permissions it was asked for",
            PosixFilePermissions.toString(Files.getPosixFilePermissions(path)),
            Matchers.equalTo("rwx------")
        );
    }
}
