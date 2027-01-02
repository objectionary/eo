/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Native;

/**
 * What the atom "errno" of {@code posix} does.
 *
 * <p>It reports the code that the last failed call left behind, as
 * {@code errno} holds it.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOerrnoλ {

    /**
     * Ctor.
     */
    private EOposix$EOerrnoλ() {
    }

    /**
     * Read the code.
     *
     * @param self The atom, which has no arguments
     * @return The code
     */
    static Phi lambda(final Phi self) {
        return Literal.number(Native.getLastError());
    }
}
