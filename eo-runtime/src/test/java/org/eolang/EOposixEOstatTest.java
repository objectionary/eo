/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.file.Path;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOposix$EOstatλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOstatTest {

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void tellsWhyItFailed(@TempDir final Path temp) {
        MatcherAssert.assertThat(
            "posix.stat did not say why it failed",
            Dataized.text(
                new Calls("posix").phi(
                    "stat", Literal.text(temp.resolve("плюшка").toString())
                ).take("message")
            ),
            Matchers.containsString("No such file")
        );
    }
}
