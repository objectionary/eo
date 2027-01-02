/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;
import org.eolang.posix.Timeval;

/**
 * What the atom "gettimeofday" of {@code posix} does.
 *
 * <p>It tells what time it is, as {@code gettimeofday(2)} does.</p>
 *
 * <p>The call can also tell the time zone, and nobody asks for it: POSIX
 * doesn't say what it means, and the libraries that needed it are gone.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOgettimeofdayλ {

    /**
     * Ctor.
     */
    private EOposix$EOgettimeofdayλ() {
    }

    /**
     * Read the clock.
     *
     * @param self The atom, which has no arguments
     * @return A filled {@code posix.time-return}
     */
    static Phi lambda(final Phi self) {
        final Timeval time = new Timeval();
        final int code = CStdLib.INSTANCE.gettimeofday(time, null);
        return Phi.Φ.take("posix").take("time-return")
            .with(0, Literal.number(code))
            .with(1, Literal.number(time.sec.longValue()))
            .with(2, Literal.number(time.usec.longValue()));
    }
}
