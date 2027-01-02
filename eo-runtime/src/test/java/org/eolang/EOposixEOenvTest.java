/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;

/**
 * Test case for {@link EOposix$EOenvλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOenvTest {

    @Test
    void refusesNameWithNul() {
        MatcherAssert.assertThat(
            "posix.env did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("env")
                        .with(0, Literal.text("плюшка\0щи"))
                        .take("code")
                ),
                "posix.env took a NUL in 'name'"
            ).getMessage(),
            Matchers.startsWith("the 'name' attribute (плюшка")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void readsValueOfVariable() {
        MatcherAssert.assertThat(
            "posix.env did not give the value that Java sees",
            Dataized.text(
                new Calls("posix").phi("env", Literal.text("PATH")).take("value")
            ),
            Matchers.equalTo(System.getenv("PATH"))
        );
    }
}
