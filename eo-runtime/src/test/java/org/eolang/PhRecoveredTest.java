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
 * Tests for {@link PhRecovered}.
 *
 * @since 0.78.0
 */
final class PhRecoveredTest {

    @Test
    void givesDataOfValue() {
        final PhData data = new PhData(new byte[] {(byte) new Random().nextInt()});
        MatcherAssert.assertThat(
            "The data of the value was not given",
            new PhRecovered(Phi.Φ.take("recovered").with(0, data)).lambda(),
            Matchers.sameInstance(data)
        );
    }

    @Test
    void givesAlternativeToFailedValue() {
        final Phi alternative = Literal.number(PhRecoveredTest.random());
        MatcherAssert.assertThat(
            "The alternative to the failed value was not given",
            new PhRecovered(
                Phi.Φ.take("recovered").with(0, Phi.Φ.take("größe")).with(0, alternative)
            ).lambda(),
            Matchers.sameInstance(alternative)
        );
    }

    @Test
    void blamesValueWithoutAttributeThatAlternativeHas() {
        MatcherAssert.assertThat(
            "The attribute that the healthy value lacks was looked for in the alternative",
            PhRecoveredTest.message(
                new PhRecovered(
                    Phi.Φ.take("recovered")
                        .with(0, Literal.number(PhRecoveredTest.random()))
                        .with(0, Literal.text("größe"))
                ).take("length")
            ),
            Matchers.equalTo("The attribute \"length\" is not found in recovered")
        );
    }

    @Test
    void refusesArgumentByPosition() {
        MatcherAssert.assertThat(
            "The argument given by position was not refused",
            PhRecoveredTest.message(
                new PhRecovered(Phi.Φ.take("recovered")).with(7, Literal.number(1.0))
            ),
            Matchers.containsString("no empty void in recovered from the position 7")
        );
    }

    @Test
    void refusesArgumentByName() {
        MatcherAssert.assertThat(
            "The argument given by name was not refused",
            PhRecoveredTest.message(
                new PhRecovered(Phi.Φ.take("recovered")).with("größe", Literal.number(1.0))
            ),
            Matchers.containsString("no empty void \"größe\" in recovered")
        );
    }

    @Test
    void givesItself() {
        final Phi phi = new PhRecovered(Phi.Φ.take("recovered"));
        MatcherAssert.assertThat(
            "The object did not give itself",
            phi.get(),
            Matchers.sameInstance(phi)
        );
    }

    @Test
    void doesNotRecoverDataFromInterruption() {
        Assertions.assertThrows(
            ExInterrupted.class,
            () -> PhRecoveredTest.interrupted().lambda(),
            "The data of the alternative was given after the order to stop"
        );
    }

    @Test
    void doesNotRecoverAttributeFromInterruption() {
        Assertions.assertThrows(
            ExInterrupted.class,
            () -> PhRecoveredTest.interrupted().take("plus"),
            "The attribute of the alternative was given after the order to stop"
        );
    }

    private static PhRecovered interrupted() {
        return new PhRecovered(
            Phi.Φ.take("recovered")
                .with(
                    0,
                    new PhRun(
                        self -> {
                            throw new ExInterrupted();
                        }
                    )
                )
                .with(0, Literal.number(PhRecoveredTest.random()))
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
