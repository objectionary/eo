/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Test case for {@link EOposix$EOopendir}.
 *
 * @since 0.77.0
 */
final class EOposixEOopendirTest {

    @Test
    void refusesPathWithNul() {
        MatcherAssert.assertThat(
            "the 'pathname' attribute of posix.opendir carrying a NUL must be refused, but it wasnt",
            Assertions.assertThrows(
                ExAbstract.class,
                () -> new Dataized(
                    new PhApplication(
                        new EOposix$EOopendir(),
                        "pathname",
                        new Data.ToPhi(String.join(String.valueOf((char) 0), "плюшка", "щи"))
                    ).take("code")
                ).take(),
                "a 'pathname' attribute of posix.opendir with a NUL was expected to fail"
            ).getMessage(),
            Matchers.allOf(
                Matchers.containsString("'pathname' attribute"),
                Matchers.containsString("NUL")
            )
        );
    }
}
