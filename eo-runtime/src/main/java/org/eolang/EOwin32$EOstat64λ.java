/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.WString;
import org.eolang.sys.Cstring;
import org.eolang.sys.win32.Errno;
import org.eolang.sys.win32.Msvcrt;
import org.eolang.sys.win32.WinStat;

/**
 * What the atom "stat64" of {@code win32} does.
 *
 * <p>It tells the mode bits and the size of the file at a path, as
 * {@code _wstat64} of msvcrt does. The size has 64 bits, so a file may be
 * bigger than two gigabytes.</p>
 *
 * <p>If the call fails, the code is {@code -1} and the message says why. The
 * reason is read right after the call, before another native call can replace
 * it.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOstat64λ {

    /**
     * Ctor.
     */
    private EOwin32$EOstat64λ() {
    }

    /**
     * Read the status.
     *
     * @param self The atom, with its argument
     * @return A filled {@code win32.stat-return}
     */
    static Phi lambda(final Phi self) {
        final WString path = new WString(
            new Cstring("the 'pathname' attribute", self.take("v🌵pathname")).it()
        );
        final WinStat info = new WinStat();
        final int code = Msvcrt.INSTANCE._wstat64(path, info);
        final Phi reason = new Errno(code).get();
        return Phi.Φ.take("win32").take("stat-return")
            .with(0, Literal.number(code))
            .with(1, reason)
            .with(2, Literal.number(info.mode & 0xFFFF))
            .with(3, Literal.number(info.bytes));
    }
}
