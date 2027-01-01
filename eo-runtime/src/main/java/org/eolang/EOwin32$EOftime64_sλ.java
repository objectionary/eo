/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.sys.win32.Msvcrt;
import org.eolang.sys.win32.Timeb;

/**
 * What the atom "ftime64-s" of {@code win32} does.
 *
 * <p>It tells what time it is, as {@code _ftime64_s} of msvcrt does.</p>
 *
 * <p>The call counts in milliseconds, while the one of POSIX counts in
 * microseconds. So the milliseconds are turned into microseconds here, and a
 * clock reads both answers in the same way.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOftime64_sλ {

    /**
     * Ctor.
     */
    private EOwin32$EOftime64_sλ() {
    }

    /**
     * Read the clock.
     *
     * @param self The atom, which has no arguments
     * @return A filled {@code win32.time-return}
     */
    static Phi lambda(final Phi self) {
        final Timeb time = new Timeb();
        final int code = Msvcrt.INSTANCE._ftime64_s(time);
        return Phi.Φ.take("win32").take("time-return")
            .with(0, Literal.number(code))
            .with(1, Literal.number(time.time))
            .with(2, Literal.number(time.millitm * 1000L));
    }
}
