/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;

/**
 * What the atom "getpid" of {@code posix} does.
 *
 * <p>It reports the identifier of the running process, as {@code getpid(2)}
 * does.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOgetpidλ {

    /**
     * Ctor.
     */
    private EOposix$EOgetpidλ() {
    }

    /**
     * Ask for the identifier.
     *
     * @param self The atom, which has no arguments
     * @return The identifier
     */
    static Phi lambda(final Phi self) {
        return Literal.number(CStdLib.INSTANCE.getpid());
    }
}
