/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.sys.win32;

import java.security.SecureRandom;
import org.eolang.Dataized;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;

/**
 * Test case for {@link Status}.
 *
 * @since 0.78.0
 */
final class StatusTest {

    @Test
    void keepsCodeOfCall() {
        final int code = new SecureRandom().nextInt(10_000);
        MatcherAssert.assertThat(
            "The code is not the one that the call gave",
            Dataized.number(Status.phi(code).take("code")),
            Matchers.equalTo((double) code)
        );
    }
}
