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
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link EOposix$EOrecvλ}.
 *
 * @since 0.77.0
 */
@ExtendWith(EphemeralResolver.class)
final class EOposixEOrecvTest {

    @RepeatedIfExceptionsTest(repeats = 3)
    @DisabledOnOs(OS.WINDOWS)
    @Timeout(value = 60L, threadMode = Timeout.ThreadMode.SEPARATE_THREAD)
    void receivesWhatOtherEndSent(@Ephemeral final int port) {
        final String sent = "größe";
        final Calls calls = new Calls("posix");
        final List<Phi> sockets = calls.sockets(port);
        final Phi size = Literal.number(sent.getBytes(StandardCharsets.UTF_8).length);
        calls.must("send", sockets.get(1), Literal.text(sent), size, Literal.number(0));
        calls.must("close", sockets.get(1));
        final Phi peeked = calls.phi(
            "recv", sockets.get(2), size, Literal.number(2)
        ).take("called");
        final Phi received = calls.phi(
            "recv", sockets.get(2), size, Literal.number(0)
        ).take("called");
        calls.must("close", sockets.get(2));
        calls.must("close", sockets.get(0));
        MatcherAssert.assertThat(
            "The bytes were not seen twice, first by a look at them and then by taking them",
            List.of(Dataized.text(peeked.take("data")), Dataized.text(received.take("data"))),
            Matchers.equalTo(List.of(sent, sent))
        );
    }
}
