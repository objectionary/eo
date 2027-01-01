/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.lang.management.ManagementFactory;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;

/**
 * Test case for {@link EOposix$EOgetpidλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOgetpidTest {

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void reportsIdentifierOfRunningProcess() {
        MatcherAssert.assertThat(
            "posix.getpid did not report the identifier of the process it runs in",
            (long) Dataized.number(Phi.Φ.take("posix").take("getpid")),
            Matchers.equalTo(ManagementFactory.getRuntimeMXBean().getPid())
        );
    }
}
