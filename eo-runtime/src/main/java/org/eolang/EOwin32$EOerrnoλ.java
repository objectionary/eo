/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.sys.win32.Msvcrt;

/**
 * What the atom "errno" of {@code win32} does.
 *
 * <p>It reports the code that the last failed call of msvcrt left behind, as
 * {@code _errno} holds it.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOerrnoλ {

    /**
     * Ctor.
     */
    private EOwin32$EOerrnoλ() {
    }

    /**
     * Read the code.
     *
     * @param self The atom, which has no arguments
     * @return The code
     */
    static Phi lambda(final Phi self) {
        return Literal.number(Msvcrt.INSTANCE._errno().getInt(0));
    }
}
