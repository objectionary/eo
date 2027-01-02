/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.UUID;
import java.util.concurrent.atomic.AtomicInteger;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/**
 * Tests for {@code file.touched}, when somebody else creates the same file.
 *
 * <p>{@code touched} asks whether the file is there and creates it if it is not.
 * Another process may create it in between, then {@code open} fails with
 * {@code EEXIST}, though everything is fine (#7077). EO has no threads, so
 * the path plays the other process here: it writes the file when
 * it is read for the second time.</p>
 *
 * @since 0.75.0
 */
final class EOfileEOtouchedTest {

    @Test
    void keepsWhatSomebodyElseWroteInBetween(@TempDir final Path temp) throws IOException {
        final Path path = temp.resolve("größe.txt");
        final String content = UUID.randomUUID().toString();
        Dataized.bytes(
            Phi.Φ.take("file")
                .with(0, EOfileEOtouchedTest.contested(path, content))
                .take("touched")
        );
        MatcherAssert.assertThat(
            "The file did not keep what somebody else wrote in between",
            Files.readString(path),
            Matchers.equalTo(content)
        );
    }

    private static Phi contested(final Path path, final String content) {
        final AtomicInteger reads = new AtomicInteger();
        return new PhRun(
            self -> {
                if (reads.incrementAndGet() == 2) {
                    try {
                        Files.writeString(path, content);
                    } catch (final IOException ex) {
                        throw new UncheckedIOException(ex);
                    }
                }
                return Literal.text(path.toString());
            }
        );
    }
}
