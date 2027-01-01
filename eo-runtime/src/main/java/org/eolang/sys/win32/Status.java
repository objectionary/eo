/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.sys.win32;

import org.eolang.Literal;
import org.eolang.Phi;

/**
 * The answer of a call that gives only a code, as a {@code win32.status-return}.
 *
 * <p>Most calls that work with files and directories say nothing more than
 * whether they worked, so all of them answer through this class.</p>
 *
 * @since 0.78.0
 */
public final class Status {

    /**
     * Ctor.
     */
    private Status() {
    }

    /**
     * Put the code and the reason of the failure into one object.
     *
     * <p>It must be asked right after the call. If the code is {@code -1}, the
     * reason is taken from {@link Errno}, and the next native call would
     * replace it.</p>
     *
     * @param code The code that the call gave
     * @return A filled {@code win32.status-return}
     */
    public static Phi phi(final int code) {
        final Phi reason = new Errno(code).get();
        return Phi.Φ.take("win32").take("status-return")
            .with(0, Literal.number(code))
            .with(1, reason);
    }
}
