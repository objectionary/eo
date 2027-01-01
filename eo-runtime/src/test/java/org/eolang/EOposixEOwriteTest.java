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
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOposix$EOwriteλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOwriteTest {

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void refusesNegativeFractionalSize() {
        MatcherAssert.assertThat(
            "posix.write did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("write")
                        .with(0, Literal.number(0))
                        .with(1, Literal.bytes(new byte[] {1, 2}))
                        .with(2, Literal.number(-0.5))
                ),
                "posix.write took a size that is a negative fraction"
            ).getMessage(),
            Matchers.startsWith("the 'size' attribute (-0.5) must be an integer")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void writesOnlyAsManyBytesAsAsked(@TempDir final Path temp) throws IOException {
        final Path path = Files.createFile(temp.resolve("щи"));
        final Calls calls = new Calls("posix");
        final Phi descriptor = calls.opened(path, 1);
        calls.must(
            "write", descriptor, Literal.bytes(new byte[] {9, 7, 5, 3}), Literal.number(3)
        );
        calls.must("close", descriptor);
        MatcherAssert.assertThat(
            "posix.write did not put the first three bytes into the file",
            Files.readAllBytes(path),
            Matchers.equalTo(new byte[] {9, 7, 5})
        );
    }
}
