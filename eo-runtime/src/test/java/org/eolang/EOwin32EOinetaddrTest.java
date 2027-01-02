/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;

/**
 * Test case for {@link EOwin32$EOinet_addrλ}.
 *
 * @since 0.78.0
 */
final class EOwin32EOinetaddrTest {

    @Test
    void refusesNul() {
        MatcherAssert.assertThat(
            "win32.inet-addr did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("inet-addr")
                        .with(0, Literal.text("плюшка\0щи"))
                ),
                "win32.inet-addr took a NUL in 'address'"
            ).getMessage(),
            Matchers.startsWith("the 'address' attribute (плюшка")
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void convertsAddress() {
        MatcherAssert.assertThat(
            "The bytes of the address are not in the order of the network",
            Dataized.number(new Calls("win32").phi("inet-addr", Literal.text("127.0.0.2"))),
            Matchers.equalTo(33_554_559.0)
        );
    }

    @Test
    @EnabledOnOs(OS.WINDOWS)
    void leavesCodeOfRefusalBehind() {
        final Calls calls = new Calls("win32");
        calls.must("wsa-startup", Literal.bytes(new byte[] {2, 2}));
        calls.number("inet-addr", Literal.text("щи"));
        final Phi error = calls.number("wsa-get-last-error");
        calls.must("wsa-cleanup");
        MatcherAssert.assertThat(
            "The code is not WSAEINVAL after a text that is no address",
            Dataized.number(error),
            Matchers.equalTo(10_022.0)
        );
    }
}
