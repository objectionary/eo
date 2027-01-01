/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import codes.ivanov.ephpo.Ephemeral;
import codes.ivanov.ephpo.EphemeralResolver;
import io.github.artsok.RepeatedIfExceptionsTest;
import java.util.List;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link EOwin32$EOconnectλ}.
 *
 * @since 0.78.0
 */
@ExtendWith(EphemeralResolver.class)
final class EOwin32EOconnectTest {

    @Test
    void refusesFractionalSocket() {
        MatcherAssert.assertThat(
            "win32.connect did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("connect")
                        .with(0, Literal.number(2.5))
                ),
                "win32.connect took a fraction in 'descriptor'"
            ).getMessage(),
            Matchers.startsWith("the socket of connect (2.5) must be an integer")
        );
    }

    @RepeatedIfExceptionsTest(repeats = 3)
    @EnabledOnOs(OS.WINDOWS)
    @Timeout(value = 60L, threadMode = Timeout.ThreadMode.SEPARATE_THREAD)
    void leavesCodeOfRefusalBehind(@Ephemeral final int port) {
        final Calls calls = new Calls("win32");
        calls.must("wsa-startup", Literal.bytes(new byte[] {2, 2}));
        final Phi socket = calls.socket();
        final Phi code = calls.number(
            "connect", socket, calls.address(port), Literal.number(16)
        );
        final Phi error = calls.number("wsa-get-last-error");
        calls.must("closesocket", socket);
        calls.must("wsa-cleanup");
        MatcherAssert.assertThat(
            "A port where nobody listens did not refuse the connection with WSAECONNREFUSED",
            List.of(Dataized.number(code), Dataized.number(error)),
            Matchers.equalTo(List.of(-1.0, 10_061.0))
        );
    }
}
