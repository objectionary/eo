/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.util.Random;
import java.util.UUID;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;

/**
 * Tests for {@link Literal}.
 *
 * @since 0.78.0
 */
final class LiteralTest {

    @Test
    void makesBytes() {
        final byte[] bytes = new byte[5];
        new Random().nextBytes(bytes);
        MatcherAssert.assertThat(
            "The bytes were not the ones given",
            Dataized.bytes(Literal.bytes(bytes)),
            Matchers.equalTo(bytes)
        );
    }

    @Test
    void makesText() {
        final String text = String.format("%s \u0000 друг 🌵 \"\\\n", UUID.randomUUID());
        MatcherAssert.assertThat(
            "The bytes were not the ones of the text in UTF-8",
            Dataized.bytes(Literal.text(text)),
            Matchers.equalTo(text.getBytes(StandardCharsets.UTF_8))
        );
    }

    @Test
    void makesTextThatDecoratesBytes() {
        final String text = UUID.randomUUID().toString();
        MatcherAssert.assertThat(
            "The raw data was not found behind the text and its bytes",
            Dataized.bytes(Literal.text(text).take("φ").take("φ")),
            Matchers.equalTo(text.getBytes(StandardCharsets.UTF_8))
        );
    }

    @Test
    void makesObjectThatIsText() {
        MatcherAssert.assertThat(
            "The text was not made of the object from the root",
            Literal.text(UUID.randomUUID().toString()),
            Matchers.instanceOf(Phi.Φ.take("string").getClass())
        );
    }

    @Test
    void takesTrueFromRoot() {
        MatcherAssert.assertThat(
            "The true boolean was not the one from the root",
            Literal.bool(true),
            Matchers.sameInstance(Phi.Φ.take("true"))
        );
    }

    @Test
    void takesFalseFromRoot() {
        MatcherAssert.assertThat(
            "The false boolean was not the one from the root",
            Literal.bool(false),
            Matchers.sameInstance(Phi.Φ.take("false"))
        );
    }

    @Test
    void makesNumberThatDecoratesBytes() {
        final double value = new Random().nextGaussian();
        MatcherAssert.assertThat(
            "The raw data was not found behind the number and its bytes",
            Dataized.bytes(Literal.number(value).take("φ").take("φ")),
            Matchers.equalTo(ByteBuffer.allocate(8).putDouble(value).array())
        );
    }
}
