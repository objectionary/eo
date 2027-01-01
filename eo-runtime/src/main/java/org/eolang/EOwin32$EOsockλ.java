/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Pointer;
import org.eolang.sys.win32.Winsock;

/**
 * What the atom "sock" of {@code win32} does.
 *
 * <p>It makes a socket, as {@code socket} of Winsock does.</p>
 *
 * <p>Winsock gives a handle where POSIX gives a small number, so EO carries
 * the handle as a number.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOsockλ {

    /**
     * Ctor.
     */
    private EOwin32$EOsockλ() {
    }

    /**
     * Make the socket.
     *
     * @param self The atom, with its arguments
     * @return The socket, or -1 if the call failed
     */
    static Phi lambda(final Phi self) {
        final int domain = Expect.integer("the 'domain' attribute", self.take("v🌵domain"));
        final int type = Expect.integer("the 'type' attribute", self.take("v🌵type"));
        final int protocol = Expect.integer("the 'protocol' attribute", self.take("v🌵protocol"));
        return Literal.number(
            Pointer.nativeValue(Winsock.INSTANCE.socket(domain, type, protocol))
        );
    }
}
