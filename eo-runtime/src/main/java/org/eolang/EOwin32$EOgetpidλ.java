/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.sys.win32.Msvcrt;

/**
 * What the atom "getpid" of {@code win32} does.
 *
 * <p>It reports the identifier of the running process, as {@code _getpid} of
 * msvcrt does.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOgetpidλ {

    /**
     * Ctor.
     */
    private EOwin32$EOgetpidλ() {
    }

    /**
     * Ask for the identifier.
     *
     * @param self The atom, which has no arguments
     * @return The identifier
     */
    static Phi lambda(final Phi self) {
        return Literal.number(Msvcrt.INSTANCE._getpid());
    }
}
