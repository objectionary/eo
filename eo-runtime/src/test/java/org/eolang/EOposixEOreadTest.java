/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;

/**
 * Test case for {@link EOposix$EOreadλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOreadTest {

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void reportsFailureOnDescriptorNobodyOpened() {
        MatcherAssert.assertThat(
            "posix.read did not fail on a descriptor that nobody opened",
            Dataized.number(
                Phi.Φ.take("posix").take("read")
                    .with(0, Literal.number(-3))
                    .with(1, Literal.number(27))
                    .take("code")
            ),
            Matchers.equalTo(-1.0)
        );
    }
}
