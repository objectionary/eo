/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Pointer;
import org.eolang.sys.win32.Winsock;

/**
 * What the atom "listen" of {@code win32} does.
 *
 * <p>It makes a socket wait for callers, as {@code listen} of Winsock
 * does.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOlistenλ {

    /**
     * Ctor.
     */
    private EOwin32$EOlistenλ() {
    }

    /**
     * Start to listen.
     *
     * @param self The atom, with its arguments
     * @return Zero if the call worked, -1 if it failed
     */
    static Phi lambda(final Phi self) {
        final Pointer socket = new Pointer(
            Expect.handle("the socket of listen", self.take("v🌵descriptor"))
        );
        final int backlog = Expect.integer("the 'backlog' attribute", self.take("v🌵backlog"));
        return Literal.number(Winsock.INSTANCE.listen(socket, backlog));
    }
}
