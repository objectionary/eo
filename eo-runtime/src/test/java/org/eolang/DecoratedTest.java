/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.Random;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Tests for {@link Decorated}.
 *
 * @since 0.78.0
 */
final class DecoratedTest {

    @Test
    void takesAttributeOfDecoratedObject() {
        final Phi value = Literal.number(DecoratedTest.random());
        MatcherAssert.assertThat(
            "The attribute of the decorated object was not taken",
            Decorated.take(
                new PhData(new byte[0]), "straße", new PhOwner("größe", value), "größe"
            ),
            Matchers.sameInstance(value)
        );
    }

    @Test
    void namesHostWhenAttributeIsAbsent() {
        MatcherAssert.assertThat(
            "The failure did not name the object that was asked first",
            DecoratedTest.message(
                Decorated.take(
                    new PhData(new byte[0]), "straße",
                    Literal.number(DecoratedTest.random()), "größe"
                )
            ),
            Matchers.equalTo("The attribute \"größe\" is not found in straße")
        );
    }

    @Test
    void keepsReasonOfAttributeThatIsTerminated() {
        MatcherAssert.assertThat(
            "The reason of the attribute that exists was not kept",
            DecoratedTest.message(
                Decorated.take(
                    new PhData(new byte[0]), "straße",
                    new PhOwner("größe", new PhBare("five").take("größe")), "größe"
                )
            ),
            Matchers.containsString("in five")
        );
    }

    @Test
    void keepsReasonOfDecoratedTerminator() {
        MatcherAssert.assertThat(
            "The reason of the decorated terminator was not kept",
            DecoratedTest.message(
                Decorated.take(
                    new PhData(new byte[0]), "straße",
                    new PhBare("five").take("höhe"), "größe"
                )
            ),
            Matchers.containsString("\"höhe\" is not found in five")
        );
    }

    private static String message(final Phi phi) {
        return Assertions.assertThrows(
            ExFailure.class, () -> Dataized.bytes(phi)
        ).getMessage();
    }

    private static double random() {
        return new Random().nextGaussian() * 1000.0;
    }
}
