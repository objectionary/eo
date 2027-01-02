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
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOposix$EOclosedirλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOclosedirTest {

    @Test
    void refusesHandleNobodyOpened() {
        MatcherAssert.assertThat(
            "posix.closedir did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("closedir")
                        .with(0, Literal.number(-42))
                        .take("code")
                ),
                "posix.closedir took an unknown handle in 'dirp'"
            ).getMessage(),
            Matchers.startsWith("the 'dirp' attribute must be an open handle, but -42")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void forgetsHandle(@TempDir final Path temp) {
        final Calls calls = new Calls("posix");
        final Phi handle = Literal.number(
            Dataized.number(calls.phi("opendir", Literal.text(temp.toString())).take("code"))
        );
        Dataized.number(calls.phi("closedir", handle).take("code"));
        MatcherAssert.assertThat(
            "The handle of a closed directory can still be used",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Handles.INSTANCE.get("the handle", (int) Dataized.number(handle)),
                "The handle stayed after posix.closedir"
            ).getMessage(),
            Matchers.containsString("must be an open handle")
        );
    }
}
