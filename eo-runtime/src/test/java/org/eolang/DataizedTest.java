/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.ByteBuffer;
import java.util.Random;
import java.util.UUID;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Tests for {@link Dataized}.
 *
 * @since 0.78.0
 */
final class DataizedTest {

    @Test
    void survivesMillionOfDecorators() {
        final byte[] bytes = new byte[5];
        new Random().nextBytes(bytes);
        Phi phi = new PhData(bytes);
        for (int idx = 0; idx < 1_000_000; ++idx) {
            phi = Phi.Φ.take("bytes").with(0, phi);
        }
        final Phi deep = phi;
        MatcherAssert.assertThat(
            "The bytes were not found behind a million of decorators",
            Dataized.bytes(deep),
            Matchers.equalTo(bytes)
        );
    }

    @Test
    void readsNumber() {
        final double value = new Random().nextGaussian();
        MatcherAssert.assertThat(
            "The number was not the one written to the bytes",
            Dataized.number(new PhData(ByteBuffer.allocate(8).putDouble(value).array())),
            Matchers.equalTo(value)
        );
    }

    @Test
    void refusesNumberOfWrongLength() {
        MatcherAssert.assertThat(
            "The failure did not tell the length of the bytes",
            Assertions.assertThrows(
                ExFailure.class, () -> Dataized.number(new PhData(new byte[11]))
            ).getMessage(),
            Matchers.containsString("11")
        );
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void readsBoolean(final boolean value) {
        MatcherAssert.assertThat(
            "The boolean was not the one behind the object",
            Dataized.bool(Literal.bool(value)),
            Matchers.equalTo(value)
        );
    }

    @ParameterizedTest
    @ValueSource(ints = {0, 2, 13})
    void refusesBooleanOfWrongLength(final int length) {
        MatcherAssert.assertThat(
            "The failure did not tell the length of the bytes",
            Assertions.assertThrows(
                ExFailure.class, () -> Dataized.bool(new PhData(new byte[length]))
            ).getMessage(),
            Matchers.containsString(String.format("a boolean of %d bytes", length))
        );
    }

    @Test
    void refusesByteThatIsNotBoolean() {
        final byte data = (byte) (new Random().nextInt(254) + 1);
        MatcherAssert.assertThat(
            "The failure did not show the wrong byte",
            Assertions.assertThrows(
                ExFailure.class, () -> Dataized.bool(new PhData(new byte[] {data}))
            ).getMessage(),
            Matchers.containsString(String.format("the byte %02X-", data))
        );
    }

    @Test
    void readsText() {
        final String text = String.format("größe 🌵 %s", UUID.randomUUID());
        MatcherAssert.assertThat(
            "The text was not the one behind the object",
            Dataized.text(Literal.text(text)),
            Matchers.equalTo(text)
        );
    }

    @Test
    void readsEmptyText() {
        MatcherAssert.assertThat(
            "The text of no bytes was not empty",
            Dataized.text(new PhData(new byte[0])),
            Matchers.emptyString()
        );
    }

    @Test
    void refusesTextOfBrokenBytes() {
        MatcherAssert.assertThat(
            "The failure did not say that the bytes are not a text",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.text(new PhData(new byte[] {'a', (byte) 0xC3, '('}))
            ).getMessage(),
            Matchers.containsString("a text of 3 bytes")
        );
    }
}
