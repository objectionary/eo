/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.posix;

import com.sun.jna.Library;
import com.sun.jna.Native;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;

/**
 * Test case for {@link CStdLib}.
 *
 * @since 0.75
 */
final class CStdLibTest {

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void passesStringsInUtfEightWhateverTheLocale() {
        MatcherAssert.assertThat(
            "the encoding of paths must be fixed, not taken from the locale of the process",
            Native.getLibraryOptions(CStdLib.class),
            Matchers.hasEntry(Library.OPTION_STRING_ENCODING, "UTF-8")
        );
    }
}
