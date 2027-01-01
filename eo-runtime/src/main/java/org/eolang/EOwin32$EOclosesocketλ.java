/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Pointer;
import org.eolang.sys.win32.Winsock;

/**
 * What the atom "closesocket" of {@code win32} does.
 *
 * <p>It gives a socket back, as {@code closesocket} of Winsock does.</p>
 *
 * <p>Winsock keeps sockets apart from the file descriptors of the C runtime,
 * so a socket is closed here and not through {@code close}.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOclosesocketλ {

    /**
     * Ctor.
     */
    private EOwin32$EOclosesocketλ() {
    }

    /**
     * Close the socket.
     *
     * @param self The atom, with its argument
     * @return Zero if the call worked, -1 if it failed
     */
    static Phi lambda(final Phi self) {
        final Pointer socket = new Pointer(
            Expect.handle("the socket of closesocket", self.take("v🌵descriptor"))
        );
        return Literal.number(Winsock.INSTANCE.closesocket(socket));
    }
}
