/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Pointer;
import org.eolang.sys.Portion;
import org.eolang.sys.win32.Winsock;

/**
 * What the atom "send" of {@code win32} does.
 *
 * <p>It sends bytes to the other end of a socket, as {@code send} of Winsock
 * does.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOsendλ {

    /**
     * Ctor.
     */
    private EOwin32$EOsendλ() {
    }

    /**
     * Send the bytes.
     *
     * @param self The atom, with its arguments
     * @return How many bytes were sent, or -1 if the call failed
     */
    static Phi lambda(final Phi self) {
        final byte[] chunk = new Portion(self.take("v🌵payload"), self.take("v🌵size")).it();
        final Pointer socket = new Pointer(
            Expect.handle("the socket of send", self.take("v🌵descriptor"))
        );
        final int flags = Expect.integer("the 'flags' attribute", self.take("v🌵flags"));
        return Literal.number(Winsock.INSTANCE.send(socket, chunk, chunk.length, flags));
    }
}
