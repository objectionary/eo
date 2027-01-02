/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.Random;
import java.util.UUID;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Test case for {@link EObytes$EOeqλ}.
 *
 * @since 0.78.0
 */
final class EObytesEOeqTest {

    @Test
    void asksArgumentForItsBytes() {
        final byte[] bytes = new byte[1 + new Random().nextInt(20)];
        new Random().nextBytes(bytes);
        MatcherAssert.assertThat(
            "The bytes were not compared with what the argument calls its bytes",
            Dataized.bool(
                Literal.bytes(bytes).take("eq").with(
                    0, new PhOwner("as-bytes", Literal.bytes(bytes.clone()))
                )
            ),
            Matchers.is(true)
        );
    }

    @Test
    void failsWithReasonOfArgumentFirst() {
        final String reason = String.format("причина %s", UUID.randomUUID());
        MatcherAssert.assertThat(
            "The argument was not read before the bytes it is compared with",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("bytes")
                        .with(0, PhTerminator.sealed("%s", "the bytes are broken"))
                        .take("eq")
                        .with(0, PhTerminator.sealed("%s", reason))
                )
            ).getMessage(),
            Matchers.equalTo(reason)
        );
    }
}
