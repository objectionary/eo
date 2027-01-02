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
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link EOposix$EOsendλ}.
 *
 * @since 0.78.0
 */
@ExtendWith(EphemeralResolver.class)
final class EOposixEOsendTest {

    @RepeatedIfExceptionsTest(repeats = 3)
    @DisabledOnOs(OS.WINDOWS)
    @Timeout(value = 60L, threadMode = Timeout.ThreadMode.SEPARATE_THREAD)
    void sendsByteOutOfBand(@Ephemeral final int port) {
        final Calls calls = new Calls("posix");
        final List<Phi> sockets = calls.sockets(port);
        calls.must(
            "send",
            sockets.get(1),
            Literal.bytes(new byte[] {42}),
            Literal.number(1),
            Literal.number(1)
        );
        calls.must("close", sockets.get(1));
        final Phi received = calls.phi(
            "recv", sockets.get(2), Literal.number(8), Literal.number(0)
        ).take("called");
        calls.must("close", sockets.get(2));
        calls.must("close", sockets.get(0));
        MatcherAssert.assertThat(
            "The byte sent with MSG_OOB came together with ordinary bytes",
            Dataized.bytes(received.take("data")).length,
            Matchers.equalTo(0)
        );
    }
}
