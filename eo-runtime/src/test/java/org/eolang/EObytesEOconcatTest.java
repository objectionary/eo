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
 * Tests for {@link EObytes$EOconcatλ}.
 *
 * @since 0.23
 */
final class EObytesEOconcatTest {

    @Test
    void refusesToMakeMoreBytesThanArrayHolds() {
        MatcherAssert.assertThat(
            "More bytes than a Java array can hold were not refused",
            Assertions.assertThrows(
                ExFailure.class,
                () -> EObytes$EOconcatλ.size(1_073_741_824, 1_073_741_825)
            ).getMessage(),
            Matchers.equalTo(
                "Can't concatenate bytes of size 1073741824 with bytes of size 1073741825: too big"
            )
        );
    }
}
