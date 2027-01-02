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
 * Test case for {@link EOdataizedλ}.
 *
 * @since 0.78.0
 */
final class EOdataizedTest {

    @Test
    void forgetsAttributesOfTarget() {
        MatcherAssert.assertThat(
            "The attribute of the target was not lost after dataization",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("dataized")
                        .with(0, Literal.number(new Random().nextGaussian()))
                        .take("plus")
                )
            ).getMessage(),
            Matchers.containsString("\"plus\"")
        );
    }
}
