/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.WString;
import org.eolang.sys.Cstring;
import org.eolang.sys.win32.Kernel32;

/**
 * What the atom "get-file-attributes" of {@code win32} does.
 *
 * <p>It reports the attribute bits of a path, as {@code GetFileAttributesW} of
 * kernel32 does.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOget_file_attributesλ {

    /**
     * Ctor.
     */
    private EOwin32$EOget_file_attributesλ() {
    }

    /**
     * Read the attributes.
     *
     * @param self The atom, with its argument
     * @return The bits, or -1 if the call failed
     */
    static Phi lambda(final Phi self) {
        final WString path = new WString(
            new Cstring("the 'pathname' attribute", self.take("v🌵pathname")).it()
        );
        return Literal.number(Kernel32.INSTANCE.GetFileAttributesW(path));
    }
}
