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
 * Test case for {@link EOposix$EOstrerrorλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOstrerrorTest {

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void refusesFractionalCode() {
        MatcherAssert.assertThat(
            "posix.strerror did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("strerror")
                        .with(0, Literal.number(2.5))
                ),
                "posix.strerror took a fraction in 'code'"
            ).getMessage(),
            Matchers.startsWith("the 'code' attribute (2.5) must be an integer")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void refusesCodeBeyondInt() {
        MatcherAssert.assertThat(
            "posix.strerror did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("strerror")
                        .with(0, Literal.number(3.0e9))
                ),
                "posix.strerror took a code beyond int in 'code'"
            ).getMessage(),
            Matchers.startsWith("the 'code' attribute (3.0E9) must fit into int range")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void explainsCode() {
        MatcherAssert.assertThat(
            "The text is not the one of ENOENT",
            Dataized.text(new Calls("posix").phi("strerror", Literal.number(2))),
            Matchers.containsString("No such file")
        );
    }
}
