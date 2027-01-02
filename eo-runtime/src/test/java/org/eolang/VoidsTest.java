/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.charset.StandardCharsets;
import java.util.Random;
import java.util.UUID;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Tests for {@link Voids}.
 *
 * @since 0.78.0
 */
final class VoidsTest {

    @Test
    void namesEmptyVoid() {
        MatcherAssert.assertThat(
            "The failure did not name the empty void and its object",
            VoidsTest.message(Voids.empty("größe", "straße")),
            Matchers.equalTo("The attribute \"größe\" of straße is not set")
        );
    }

    @Test
    void addsReasonToEmptyVoid() {
        final String reason = VoidsTest.reason();
        MatcherAssert.assertThat(
            "The reason given to the empty void was not added",
            VoidsTest.message(
                Voids.empty("größe", "straße").with(0, VoidsTest.text(reason))
            ),
            Matchers.equalTo(
                String.format("The attribute \"größe\" of straße is not set: %s", reason)
            )
        );
    }

    @Test
    void refusesArgumentByPosition() {
        final int pos = new Random().nextInt(100);
        MatcherAssert.assertThat(
            "The failure did not name the position and the object",
            VoidsTest.message(Voids.refused(pos, "straße")),
            Matchers.equalTo(
                String.format("There is no empty void in straße from the position %d on", pos)
            )
        );
    }

    @Test
    void refusesArgumentByName() {
        MatcherAssert.assertThat(
            "The failure did not name the void and the object",
            VoidsTest.message(Voids.refused("größe", "straße")),
            Matchers.equalTo("There is no empty void \"größe\" in straße")
        );
    }

    @Test
    void refusesArgumentByNameWithoutCactus() {
        MatcherAssert.assertThat(
            "The failure did not name the void the way it is written in EO",
            VoidsTest.message(Voids.refused("v🌵größe", "straße")),
            Matchers.equalTo("There is no empty void \"größe\" in straße")
        );
    }

    @Test
    void addsNothingToRefusalByPosition() {
        MatcherAssert.assertThat(
            "The argument given to the refusal by position was taken as its reason",
            VoidsTest.message(
                Voids.refused(1, "straße").with(0, VoidsTest.text(VoidsTest.reason()))
            ),
            Matchers.equalTo("There is no empty void in straße from the position 1 on")
        );
    }

    @Test
    void addsNothingToRefusalByName() {
        MatcherAssert.assertThat(
            "The argument given to the refusal by name was taken as its reason",
            VoidsTest.message(
                Voids.refused("größe", "straße").with(0, VoidsTest.text(VoidsTest.reason()))
            ),
            Matchers.equalTo("There is no empty void \"größe\" in straße")
        );
    }

    private static String message(final Phi phi) {
        return Assertions.assertThrows(
            ExFailure.class, () -> Dataized.bytes(phi)
        ).getMessage();
    }

    private static String reason() {
        return String.format("причина %s", UUID.randomUUID());
    }

    private static Phi text(final String text) {
        return new PhData(text.getBytes(StandardCharsets.UTF_8));
    }
}
