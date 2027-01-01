/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.sys.win32.Winsock;

/**
 * What the atom "wsa-cleanup" of {@code win32} does.
 *
 * <p>It gives the sockets of Windows back, as {@code WSACleanup} of Winsock
 * does.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOwsa_cleanupλ {

    /**
     * Ctor.
     */
    private EOwin32$EOwsa_cleanupλ() {
    }

    /**
     * Stop using Winsock.
     *
     * @param self The atom, which has no arguments
     * @return Zero if the call worked, -1 if it failed
     */
    static Phi lambda(final Phi self) {
        return Literal.number(Winsock.INSTANCE.WSACleanup());
    }
}
