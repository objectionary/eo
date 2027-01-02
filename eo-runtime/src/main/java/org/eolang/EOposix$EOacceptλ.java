/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Structure;
import com.sun.jna.ptr.IntByReference;
import org.eolang.posix.CStdLib;
import org.eolang.sys.Sockaddr;

/**
 * What the atom "accept" of {@code posix} does.
 *
 * <p>It takes the first caller waiting on a socket, as {@code accept(2)}
 * does.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOacceptλ {

    /**
     * Ctor.
     */
    private EOposix$EOacceptλ() {
    }

    /**
     * Accept a connection.
     *
     * @param self The atom, with its arguments
     * @return The descriptor of the new socket, or -1 if the call failed
     */
    static Phi lambda(final Phi self) {
        final int descriptor = Expect.integer(
            "the 'descriptor' attribute", self.take("v🌵descriptor")
        );
        final Structure address = new Sockaddr(self.take("v🌵sockaddr")).it();
        final int length = Expect.integer("the 'length' attribute", self.take("v🌵length"));
        return Literal.number(
            CStdLib.INSTANCE.accept(descriptor, address, new IntByReference(length))
        );
    }
}
