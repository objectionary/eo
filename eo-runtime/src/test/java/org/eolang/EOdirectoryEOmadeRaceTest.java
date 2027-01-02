/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.file.Path;
import java.util.concurrent.atomic.AtomicInteger;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/**
 * Tests for {@code directory.made}, when somebody else makes the same directory.
 *
 * <p>{@code made} asks whether the directory is there and makes it if it is not.
 * Another process may make it in between, then {@code mkdir} fails with
 * {@code EEXIST}, though everything is fine (#7080). EO has no threads, so
 * the path plays the other process here: it makes the directory when
 * it is read for the second time.</p>
 *
 * @since 0.75.0
 */
final class EOdirectoryEOmadeRaceTest {

    @Test
    void givesDirectoryMadeBySomebodyElseInBetween(@TempDir final Path temp) {
        MatcherAssert.assertThat(
            "The directory that somebody else made in between was not given",
            Dataized.bool(
                Phi.Φ.take("directory")
                    .with(
                        0,
                        Phi.Φ.take("file").with(
                            0, EOdirectoryEOmadeRaceTest.contested(temp.resolve("größe"))
                        )
                    )
                    .take("made")
                    .take("exists")
            ),
            Matchers.equalTo(true)
        );
    }

    private static Phi contested(final Path path) {
        final AtomicInteger reads = new AtomicInteger();
        return new PhRun(
            self -> {
                if (reads.incrementAndGet() == 2 && !path.toFile().mkdir()) {
                    throw new IllegalStateException("The directory was there too early");
                }
                return Literal.text(path.toString());
            }
        );
    }
}
