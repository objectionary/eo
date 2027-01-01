/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.UUID;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;

/**
 * Test case for {@link EOwin32$EOenvλ}.
 *
 * @since 0.77.0
 */
final class EOwin32EOenvTest {

    @Test
    void refusesNameWithNul() {
        MatcherAssert.assertThat(
            "win32.env did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("env")
                        .with(0, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "win32.env took a NUL in 'name'"
            ).getMessage(),
            Matchers.startsWith("the 'name' attribute (плюшка")
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void tellsThatVariableIsSet() {
        MatcherAssert.assertThat(
            "win32.env did not say that PATH is set",
            Dataized.bool(
                Phi.Φ.take("win32").take("env").with(0, Literal.text("PATH")).take("code")
            ),
            Matchers.is(true)
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void tellsThatVariableIsMissing() {
        MatcherAssert.assertThat(
            "win32.env did not say that the variable is missing",
            Dataized.bool(
                Phi.Φ.take("win32").take("env")
                    .with(0, Literal.text(String.format("EO_%s", UUID.randomUUID())))
                    .take("code")
            ),
            Matchers.is(false)
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void readsValueOfVariable() {
        MatcherAssert.assertThat(
            "win32.env did not give the value that Java sees",
            Dataized.text(
                new Calls("win32").phi("env", Literal.text("OS")).take("value")
            ),
            Matchers.equalTo(System.getenv("OS"))
        );
    }
}
