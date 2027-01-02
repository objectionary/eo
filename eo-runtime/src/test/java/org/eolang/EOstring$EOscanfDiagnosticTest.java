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
 * Tests for the failures of {@code string.scanf}.
 *
 * <p>EO code can't read the reason of a failure, so a test in EO only sees
 * that there is one.</p>
 *
 * @since 0.61.0
 * @checkstyle IllegalIdentifierNameCheck (5 lines)
 * @checkstyle TrailingCommentCheck (4 lines)
 */
@SuppressWarnings("JTCOP.RuleAllTestsHaveProductionClass")
final class EOstring$EOscanfDiagnosticTest { // NOPMD (EO uses dollar signs)

    @Test
    void namesConversionWithSinglePercent() {
        MatcherAssert.assertThat(
            "The failure did not name the conversion the way it is written in the format",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Literal.text("%d")
                        .take("scanf")
                        .with(0, Literal.text("99999999999999999999"))
                        .take("head")
                )
            ).getMessage(),
            Matchers.equalTo("The number doesn't fit into long range for the '%d' conversion")
        );
    }
}
