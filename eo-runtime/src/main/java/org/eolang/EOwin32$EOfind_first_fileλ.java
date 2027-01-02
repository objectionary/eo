/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Native;
import com.sun.jna.Pointer;
import com.sun.jna.WString;
import org.eolang.sys.Cstring;
import org.eolang.sys.Handles;
import org.eolang.sys.win32.Kernel32;
import org.eolang.sys.win32.WinFindData;

/**
 * What the atom "find-first-file" of {@code win32} does.
 *
 * <p>It starts a search in a directory, as {@code FindFirstFileW} of kernel32
 * does.</p>
 *
 * <p>The code is the number under which {@link Handles} keeps the search.
 * Unlike {@code opendir}, the call opens and reads at once, so the name of the
 * first entry comes with it, and the message is an empty text. If the call
 * fails, the code is {@code -1}, the name is empty, and the message has the
 * number of the error. It is read right after the call, before another native
 * call can replace it.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOfind_first_fileλ {

    /**
     * Ctor.
     */
    private EOwin32$EOfind_first_fileλ() {
    }

    /**
     * Start the search.
     *
     * @param self The atom, with its argument
     * @return A filled {@code win32.search-return}
     */
    static Phi lambda(final Phi self) {
        final WString pattern = new WString(
            new Cstring("the 'pattern' attribute", self.take("v🌵pattern")).it()
        );
        final WinFindData data = new WinFindData();
        final Pointer search = Kernel32.INSTANCE.FindFirstFileW(pattern, data);
        final int code;
        final String name;
        final String message;
        if (search == null || Pointer.nativeValue(search) == -1L) {
            message = String.format("Win32 error %d", Native.getLastError());
            code = -1;
            name = "";
        } else {
            message = "";
            code = Handles.INSTANCE.add(search);
            name = data.filename();
        }
        return Phi.Φ.take("win32").take("search-return")
            .with(0, Literal.number(code))
            .with(1, Literal.text(name))
            .with(2, Literal.text(message));
    }
}
