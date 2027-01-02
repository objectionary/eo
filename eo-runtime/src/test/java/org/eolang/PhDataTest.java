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
 * Tests for {@link PhData}.
 *
 * @since 0.78.0
 */
final class PhDataTest {

    @Test
    void givesItselfAsArgument() {
        final Phi data = new PhData(PhDataTest.random());
        MatcherAssert.assertThat(
            "The bytes were not the same object after they became an argument",
            Phi.Φ.take("bytes").with(0, data).take("φ"),
            Matchers.sameInstance(data)
        );
    }

    @Test
    void survivesChangeOfSourceArray() {
        final byte[] bytes = PhDataTest.random();
        final byte[] expected = bytes.clone();
        final Phi data = new PhData(bytes);
        bytes[0] += 1;
        MatcherAssert.assertThat(
            "The bytes did not survive a change of the source array",
            Dataized.bytes(data),
            Matchers.equalTo(expected)
        );
    }

    @Test
    void survivesChangeOfReturnedArray() {
        final byte[] bytes = PhDataTest.random();
        final Phi data = new PhData(bytes);
        Dataized.bytes(data)[0] += 1;
        MatcherAssert.assertThat(
            "The bytes did not survive a change of the returned array",
            Dataized.bytes(data),
            Matchers.equalTo(bytes)
        );
    }

    @Test
    void namesMissingAttributeWhenItIsDataized() {
        final String name = UUID.randomUUID().toString();
        MatcherAssert.assertThat(
            "The failure did not name the missing attribute",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(new PhData(PhDataTest.random()).take(name))
            ).getMessage(),
            Matchers.containsString(name)
        );
    }

    @Test
    void refusesArgumentByPosition() {
        MatcherAssert.assertThat(
            "The argument was not refused by an object without voids",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    new PhData(PhDataTest.random()).with(
                        0, new PhData(PhDataTest.random())
                    )
                )
            ).getMessage(),
            Matchers.containsString("no empty void in raw bytes from the position 0")
        );
    }

    @Test
    void refusesArgumentByName() {
        MatcherAssert.assertThat(
            "The named argument was not refused by an object without voids",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    new PhData(PhDataTest.random()).with(
                        "größe", new PhData(PhDataTest.random())
                    )
                )
            ).getMessage(),
            Matchers.containsString("no empty void \"größe\" in raw bytes")
        );
    }

    private static byte[] random() {
        final byte[] bytes = new byte[13];
        new Random().nextBytes(bytes);
        return bytes;
    }
}
