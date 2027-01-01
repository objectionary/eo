/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.file.Path;
import org.eolang.sys.Handles;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOwin32$EOfind_closeλ}.
 *
 * @since 0.78.0
 */
final class EOwin32EOfindcloseTest {

    @Test
    void refusesSearchNobodyOpened() {
        MatcherAssert.assertThat(
            "win32.find-close did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("find-close")
                        .with(0, Literal.number(-42))
                ),
                "win32.find-close took an unknown handle in 'search'"
            ).getMessage(),
            Matchers.startsWith("the 'search' attribute must be an open handle, but -42")
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void forgetsSearch(@TempDir final Path temp) {
        final Calls calls = new Calls("win32");
        final Phi search = Literal.number(
            Dataized.number(
                calls.phi(
                    "find-first-file", Literal.text(String.format("%s\\*", temp))
                ).take("code")
            )
        );
        calls.must("find-close", search);
        MatcherAssert.assertThat(
            "A search that is closed can still be used",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Handles.INSTANCE.get("the search", (int) Dataized.number(search)),
                "The search stayed after win32.find-close"
            ).getMessage(),
            Matchers.containsString("must be an open handle")
        );
    }
}
