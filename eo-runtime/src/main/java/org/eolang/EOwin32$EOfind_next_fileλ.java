/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Pointer;
import org.eolang.sys.Handles;
import org.eolang.sys.win32.Kernel32;
import org.eolang.sys.win32.WinFindData;

/**
 * What the atom "find-next-file" of {@code win32} does.
 *
 * <p>It takes the next name that a search found in a directory, as
 * {@code FindNextFileW} of kernel32 does.</p>
 *
 * <p>The name comes with the code {@code 0}. When there are no more names, the
 * code is {@code -1} and the name is an empty text, which tells EO to
 * stop.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOfind_next_fileλ {

    /**
     * Ctor.
     */
    private EOwin32$EOfind_next_fileλ() {
    }

    /**
     * Read the next name.
     *
     * @param self The atom, with its argument
     * @return A filled {@code win32.dir-return}
     */
    static Phi lambda(final Phi self) {
        final Pointer search = Handles.INSTANCE.get(
            "the 'search' attribute",
            Expect.integer("the 'search' attribute", self.take("v🌵search"))
        );
        final WinFindData data = new WinFindData();
        final int code;
        final String name;
        if (Kernel32.INSTANCE.FindNextFileW(search, data)) {
            code = 0;
            name = data.filename();
        } else {
            code = -1;
            name = "";
        }
        return Phi.Φ.take("win32").take("dir-return")
            .with(0, Literal.number(code))
            .with(1, Literal.text(name));
    }
}
