/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Pointer;
import org.eolang.sys.Intake;
import org.eolang.sys.win32.Winsock;

/**
 * What the atom "recv" of {@code win32} does.
 *
 * <p>It receives up to a given number of bytes from a socket, as {@code recv}
 * of Winsock does.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOrecvλ {

    /**
     * Ctor.
     */
    private EOwin32$EOrecvλ() {
    }

    /**
     * Receive the bytes.
     *
     * @param self The atom, with its arguments
     * @return A filled {@code win32.read-return}
     */
    static Phi lambda(final Phi self) {
        return new Intake(
            self.take("v🌵size"),
            Phi.Φ.take("win32").take("read-return"),
            (buffer, size) -> {
                final Pointer socket = new Pointer(
                    Expect.handle("the socket of recv", self.take("v🌵descriptor"))
                );
                final int flags = Expect.integer("the 'flags' attribute", self.take("v🌵flags"));
                return Winsock.INSTANCE.recv(socket, buffer, size, flags);
            }
        ).it();
    }
}
