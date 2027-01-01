/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;
import org.eolang.sys.Portion;

/**
 * What the atom "write" of {@code posix} does.
 *
 * <p>It writes the head of a buffer to a descriptor, as {@code write(2)}
 * does.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOwriteλ {

    /**
     * Ctor.
     */
    private EOposix$EOwriteλ() {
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
        return Literal.number(CStdLib.INSTANCE.write(descriptor, chunk, chunk.length));
    }
}
