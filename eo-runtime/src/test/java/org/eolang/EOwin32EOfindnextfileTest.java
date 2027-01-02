/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collection;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOwin32$EOfind_next_fileλ}.
 *
 * @since 0.77.0
 */
final class EOwin32EOfindnextfileTest {

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void leavesNameEmptyAtTheEnd(@TempDir final Path temp) throws IOException {
        final Path file = Files.createFile(temp.resolve("плюшка"));
        MatcherAssert.assertThat(
            "The name after the last one is not empty",
            Dataized.text(
                Phi.Φ.take("win32").take("find-next-file").with(
                    0,
                    Literal.number(
                        Dataized.number(
                            Phi.Φ.take("win32").take("find-first-file")
                                .with(0, Literal.text(file.toString()))
                                .take("code")
                        )
                    )
                ).take("name")
            ),
            Matchers.emptyString()
        );
    }

    @Test
    void refusesSearchNobodyOpened() {
        MatcherAssert.assertThat(
            "win32.find-next-file did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("find-next-file")
                        .with(0, Literal.number(-42))
                        .take("code")
                ),
                "win32.find-next-file took an unknown handle in 'search'"
            ).getMessage(),
            Matchers.startsWith("the 'search' attribute must be an open handle, but -42")
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void namesEveryEntry(@TempDir final Path temp) throws IOException {
        Files.createFile(temp.resolve("щи"));
        final Calls calls = new Calls("win32");
        final Phi search = calls.phi(
            "find-first-file", Literal.text(String.format("%s\\*", temp))
        ).take("called");
        final Collection<String> names = new ArrayList<>(3);
        names.add(Dataized.text(search.take("name")));
        Phi entry = calls.phi("find-next-file", search.take("code")).take("called");
        while (Dataized.number(entry.take("code")) == 0.0) {
            names.add(Dataized.text(entry.take("name")));
            entry = calls.phi("find-next-file", search.take("code")).take("called");
        }
        calls.must("find-close", search.take("code"));
        MatcherAssert.assertThat(
            "The names are not the ones of the file and of the two dots",
            names,
            Matchers.containsInAnyOrder(".", "..", "щи")
        );
    }
}
