/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Pointer;
import org.eolang.sys.Handles;
import org.eolang.sys.win32.Kernel32;

/**
 * What the atom "find-close" of {@code win32} does.
 *
 * <p>It ends a search in a directory, as {@code FindClose} of kernel32
 * does.</p>
 *
 * <p>{@link Handles} forgets the search first, so its number means nothing any
 * more, and closing it twice is refused before it reaches the kernel.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOfind_closeλ {

    /**
     * Ctor.
     */
    private EOwin32$EOfind_closeλ() {
    }

    /**
     * End the search.
     *
     * @param self The atom, with its argument
     * @return Zero if the call worked, -1 if it failed
     */
    static Phi lambda(final Phi self) {
        final Pointer search = Handles.INSTANCE.remove(
            "the 'search' attribute",
            Expect.integer("the 'search' attribute", self.take("v🌵search"))
        );
        final int code;
        if (Kernel32.INSTANCE.FindClose(search)) {
            code = 0;
        } else {
            code = -1;
        }
        return Literal.number(code);
    }
}
