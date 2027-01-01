/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Pointer;
import com.sun.jna.Structure;
import org.eolang.sys.Sockaddr;
import org.eolang.sys.win32.Winsock;

/**
 * What the atom "bind" of {@code win32} does.
 *
 * <p>It gives a socket the address it will answer on, as {@code bind} of
 * Winsock does.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EObindλ {

    /**
     * Ctor.
     */
    private EOwin32$EObindλ() {
    }

    /**
     * Bind the socket.
     *
     * @param self The atom, with its arguments
     * @return Zero if the call worked, -1 if it failed
     */
    static Phi lambda(final Phi self) {
        final Pointer socket = new Pointer(
            Expect.handle("the socket of bind", self.take("v🌵descriptor"))
        );
        final Structure address = new Sockaddr(self.take("v🌵sockaddr")).it();
        final int length = Expect.integer("the 'length' attribute", self.take("v🌵length"));
        return Literal.number(Winsock.INSTANCE.bind(socket, address, length));
    }
}
