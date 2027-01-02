/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Native;
import org.eolang.sys.win32.Winsock;

/**
 * What the atom "wsa-get-last-error" of {@code win32} does.
 *
 * <p>It tells what went wrong in the last call of Winsock, as
 * {@code WSAGetLastError} does.</p>
 *
 * <p>The function itself is never called. What it reads is overwritten by the
 * code that stands between Java and the library, so the copy is read that JNA
 * takes right after every call. {@link Winsock#WSASetLastError(int)} says more
 * about it.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOwsa_get_last_errorλ {

    /**
     * Ctor.
     */
    private EOwin32$EOwsa_get_last_errorλ() {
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
