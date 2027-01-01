/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.sys;

import java.security.SecureRandom;
import org.eolang.Dataized;
import org.eolang.ExFailure;
import org.eolang.Literal;
import org.eolang.Phi;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Test case for {@link Intake}.
 *
 * @since 0.77.0
 */
final class IntakeTest {

    @Test
    void handsBackOnlyTheBytesTheCallFilled() {
        MatcherAssert.assertThat(
            "the data must not carry the part of the buffer the call left untouched",
            Dataized.bytes(
                new Intake(
                    Literal.number(new SecureRandom().nextInt(512) + 64),
                    Phi.Φ.take("posix").take("read-return"),
                    (buffer, wanted) -> 13
                ).it().take("data")
            ).length,
            Matchers.equalTo(13)
        );
    }

    @Test
    void handsBackNoBytesWhenTheCallFails() {
        MatcherAssert.assertThat(
            "a failed call must not hand back a buffer it never filled",
            Dataized.bytes(
                new Intake(
                    Literal.number(41),
                    Phi.Φ.take("posix").take("read-return"),
                    (buffer, wanted) -> -1
                ).it().take("data")
            ).length,
            Matchers.equalTo(0)
        );
    }

    @ParameterizedTest
    @ValueSource(doubles = {-7.0, Integer.MAX_VALUE})
    void refusesSizeNoBufferCanHave(final double size) {
        Assertions.assertThrows(
            ExFailure.class,
            () -> new Intake(
                Literal.number(size),
                Phi.Φ.take("posix").take("read-return"),
                (buffer, wanted) -> 0
            ).it(),
            String.format("a size of %s was expected to be refused before the call is made", size)
        );
    }
}
