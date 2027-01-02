/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.List;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;

/**
 * Test case for {@link EOwin32$EOclosesocketλ}.
 *
 * @since 0.78.0
 */
final class EOwin32EOclosesocketTest {

    @Test
    void refusesFractionalSocket() {
        MatcherAssert.assertThat(
            "win32.closesocket did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("closesocket")
                        .with(0, Literal.number(2.5))
                ),
                "win32.closesocket took a fraction in 'descriptor'"
            ).getMessage(),
            Matchers.startsWith("the socket of closesocket (2.5) must be an integer")
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void closesSocketOnlyOnce() {
        final Calls calls = new Calls("win32");
        calls.must("wsa-startup", Literal.bytes(new byte[] {2, 2}));
        final Phi socket = calls.socket();
        final Phi first = calls.number("closesocket", socket);
        final Phi second = calls.number("closesocket", socket);
        calls.must("wsa-cleanup");
        MatcherAssert.assertThat(
            "The socket was not closed by the first call",
            List.of(Dataized.number(first), Dataized.number(second)),
            Matchers.equalTo(List.of(0.0, -1.0))
        );
    }
}
