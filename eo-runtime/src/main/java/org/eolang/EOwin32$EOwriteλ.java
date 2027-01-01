/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.sys.Portion;
import org.eolang.sys.win32.Msvcrt;

/**
 * What the atom "write" of {@code win32} does.
 *
 * <p>It writes the head of a buffer to a descriptor, as {@code _write} of
 * msvcrt does.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOwriteλ {

    /**
     * Ctor.
     */
    private EOwin32$EOwriteλ() {
    }

    /**
     * Write the bytes.
     *
     * @param self The atom, with its arguments
     * @return How many bytes were written, or -1 if the call failed
     */
    static Phi lambda(final Phi self) {
        final byte[] chunk = new Portion(self.take("v🌵payload"), self.take("v🌵size")).it();
        final int descriptor = Expect.integer(
            "the 'descriptor' attribute", self.take("v🌵descriptor")
        );
        return Literal.number(Msvcrt.INSTANCE._write(descriptor, chunk, chunk.length));
    }
}
