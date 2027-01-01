/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Structure;
import org.eolang.posix.CStdLib;
import org.eolang.sys.Sockaddr;

/**
 * What the atom "bind" of {@code posix} does.
 *
 * <p>It gives a socket the address it will answer on, as {@code bind(2)}
 * does.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EObindλ {

    /**
     * Ctor.
     */
    private EOposix$EObindλ() {
    }

    /**
     * Bind the socket.
     *
     * @param self The atom, with its arguments
     * @return Zero if the call worked, -1 if it failed
     */
    static Phi lambda(final Phi self) {
        final int descriptor = Expect.integer(
            "the 'descriptor' attribute", self.take("v🌵descriptor")
        );
        final Structure address = new Sockaddr(self.take("v🌵sockaddr")).it();
        final int length = Expect.integer("the 'length' attribute", self.take("v🌵length"));
        return Literal.number(CStdLib.INSTANCE.bind(descriptor, address, length));
    }
}
