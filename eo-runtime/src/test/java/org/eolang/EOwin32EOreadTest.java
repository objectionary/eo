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
 * Test case for {@link EOwin32$EOreadλ}.
 *
 * @since 0.77.0
 */
final class EOwin32EOreadTest {

    @Test
    @DisabledOnOs({OS.MAC, OS.LINUX})
    void reportsFailureOnDescriptorNobodyOpened() {
        MatcherAssert.assertThat(
            "win32.read did not fail on a descriptor that nobody opened",
            Dataized.number(
                Phi.Φ.take("win32").take("read")
                    .with(0, Literal.number(-3))
                    .with(1, Literal.number(27))
                    .take("code")
            ),
            Matchers.equalTo(-1.0)
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void readsOnlyAsManyBytesAsAsked(@TempDir final Path temp) throws IOException {
        final Calls calls = new Calls("win32");
        final Phi descriptor = calls.opened(
            Files.write(temp.resolve("щи"), new byte[] {9, 7, 5, 3}), 0
        );
        final Phi answer = calls.phi("read", descriptor, Literal.number(3)).take("called");
        calls.must("close", descriptor);
        MatcherAssert.assertThat(
            "The bytes are not the first three of the file",
            Dataized.bytes(answer.take("data")),
            Matchers.equalTo(new byte[] {9, 7, 5})
        );
    }
}
