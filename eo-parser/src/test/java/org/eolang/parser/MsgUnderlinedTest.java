/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.parser;

import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;

/**
 * Test case for {@link MsgUnderlined}.
 *
 * @since 0.50
 */
final class MsgUnderlinedTest {

    @Test
    void underlinesWholeLineWhenFromIsNegative() {
        MatcherAssert.assertThat(
            "a negative starting position leaves part of the line without an underline",
            new MsgUnderlined("hello", -1, 3).formatted(),
            Matchers.equalTo(String.format("hello%n^^^^^"))
        );
    }

    @Test
    void clampsCaretRunToLineLengthRemainingAfterFrom() {
        MatcherAssert.assertThat(
            "the underline extends past the end of the line",
            new MsgUnderlined("0123456789", 8, 5).formatted(),
            Matchers.equalTo(String.format("0123456789%n        ^^"))
        );
    }

    @Test
    void leavesUnderlineEmptyWhenFromReachesLineEnd() {
        MatcherAssert.assertThat(
            "a starting position at the end of the line produces a caret",
            new MsgUnderlined("abc", 3, 2).formatted(),
            Matchers.equalTo(String.format("abc%n"))
        );
    }
}
