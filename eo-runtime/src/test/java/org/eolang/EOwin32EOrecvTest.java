/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import codes.ivanov.ephpo.Ephemeral;
import codes.ivanov.ephpo.EphemeralResolver;
import io.github.artsok.RepeatedIfExceptionsTest;
import java.nio.charset.StandardCharsets;
import java.util.List;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.EnabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link EOwin32$EOrecvλ}.
 *
 * @since 0.77.0
 */
@ExtendWith(EphemeralResolver.class)
final class EOwin32EOrecvTest {

    @Test
    void refusesFractionalSocket() {
        MatcherAssert.assertThat(
            "win32.recv did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("win32").take("recv")
                        .with(0, Literal.number(2.5))
                        .with(1, Literal.number(16))
                ),
                "win32.recv took a fraction in 'descriptor'"
            ).getMessage(),
            Matchers.startsWith("the socket of recv (2.5) must be an integer")
        );
    }

    @Test
    @DisabledOnOs({OS.MAC, OS.LINUX})
    void reportsFailureOnSocketNobodyOpened() {
        MatcherAssert.assertThat(
            "win32.recv did not fail on a socket that nobody opened",
            Dataized.number(
                new Calls("win32").phi(
                    "recv", Literal.number(-1), Literal.number(16), Literal.number(0)
                ).take("code")
            ),
            Matchers.equalTo(-1.0)
        );
    }

    @RepeatedIfExceptionsTest(repeats = 3)
    @EnabledOnOs(OS.WINDOWS)
    @Timeout(value = 60L, threadMode = Timeout.ThreadMode.SEPARATE_THREAD)
    void receivesWhatOtherEndSent(@Ephemeral final int port) {
        final String sent = "größe";
        final Calls calls = new Calls("win32");
        calls.must("wsa-startup", Literal.bytes(new byte[] {2, 2}));
        final List<Phi> sockets = calls.sockets(port);
        final Phi size = Literal.number(sent.getBytes(StandardCharsets.UTF_8).length);
        calls.must("send", sockets.get(1), Literal.text(sent), size, Literal.number(0));
        calls.must("closesocket", sockets.get(1));
        final Phi peeked = calls.phi(
            "recv", sockets.get(2), size, Literal.number(2)
        ).take("called");
        final Phi received = calls.phi(
            "recv", sockets.get(2), size, Literal.number(0)
        ).take("called");
        calls.must("closesocket", sockets.get(2));
        calls.must("closesocket", sockets.get(0));
        calls.must("wsa-cleanup");
        MatcherAssert.assertThat(
            "The bytes were not seen twice, first by a look at them and then by taking them",
            List.of(Dataized.text(peeked.take("data")), Dataized.text(received.take("data"))),
            Matchers.equalTo(List.of(sent, sent))
        );
    }
}
