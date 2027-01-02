/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;

/**
 * Tests for {@link EOos$EOnameλ}.
 *
 * @since 0.40
 */
final class EOosEOnameTest {

    @Test
    void namesSystemAsJavaDoes() {
        MatcherAssert.assertThat(
            "The name of the system was not the one that Java knows",
            Dataized.text(EOos$EOnameλ.lambda(Phi.Φ.take("os").take("name"))),
            Matchers.equalTo(System.getProperty("os.name"))
        );
    }
}
