/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;
import org.eolang.sys.Portion;

/**
 * What the atom "send" of {@code posix} does.
 *
 * <p>It sends bytes to the other end of a socket, as {@code send(2)} does.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOsendλ {

    /**
     * Ctor.
     */
    private EOposix$EOsendλ() {
    }

    /**
     * Send the bytes.
     *
     * @param self The atom, with its arguments
     * @return How many bytes were sent, or -1 if the call failed
     */
    static Phi lambda(final Phi self) {
        final byte[] chunk = new Portion(self.take("v🌵payload"), self.take("v🌵size")).it();
        final int descriptor = Expect.integer(
            "the 'descriptor' attribute", self.take("v🌵descriptor")
        );
        final int flags = Expect.integer("the 'flags' attribute", self.take("v🌵flags"));
        return Literal.number(CStdLib.INSTANCE.send(descriptor, chunk, chunk.length, flags));
    }
}
