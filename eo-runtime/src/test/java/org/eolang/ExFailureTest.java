/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.UUID;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;

/**
 * Tests for {@link ExFailure}.
 *
 * @since 0.78.0
 */
final class ExFailureTest {

    @Test
    void saysWhatWentWrong() {
        final String reason = String.format("größe %s", UUID.randomUUID());
        MatcherAssert.assertThat(
            "The message was not made of the format and its argument",
            new ExFailure("straße: %s", reason).getMessage(),
            Matchers.equalTo(String.format("straße: %s", reason))
        );
    }

    @Test
    void saysSomethingWithoutReason() {
        MatcherAssert.assertThat(
            "The failure without a reason did not say what happened",
            new ExFailure(() -> "").getMessage(),
            Matchers.equalTo("The ⊥ object is a terminated computation and cannot be used")
        );
    }

    @Test
    void keepsReasonEmpty() {
        MatcherAssert.assertThat(
            "The reason that nobody gave was not empty",
            new ExFailure(() -> "").reason(),
            Matchers.emptyString()
        );
    }
}
