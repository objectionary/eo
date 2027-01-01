/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Pointer;
import com.sun.jna.Structure;
import com.sun.jna.ptr.IntByReference;
import org.eolang.sys.Sockaddr;
import org.eolang.sys.win32.Winsock;

/**
 * What the atom "accept" of {@code win32} does.
 *
 * <p>It takes the first caller waiting on a socket, as {@code accept} of
 * Winsock does.</p>
 *
 * <p>Winsock gives a handle where POSIX gives a small number, so EO carries
 * the handle as a number.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOacceptλ {

    /**
     * Ctor.
     */
    private EOwin32$EOacceptλ() {
    }

    /**
     * Accept a connection.
     *
     * @param self The atom, with its arguments
     * @return The new socket, or -1 if the call failed
     */
    static Phi lambda(final Phi self) {
        final Pointer socket = new Pointer(
            Expect.handle("the socket of accept", self.take("v🌵descriptor"))
        );
        final Structure address = new Sockaddr(self.take("v🌵sockaddr")).it();
        final int length = Expect.integer("the 'length' attribute", self.take("v🌵length"));
        return Literal.number(
            Pointer.nativeValue(
                Winsock.INSTANCE.accept(socket, address, new IntByReference(length))
            )
        );
    }
}
