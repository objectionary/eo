/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;

/**
 * What the atom "close" of {@code posix} does.
 *
 * <p>It gives a descriptor back, as {@code close(2)} does.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOcloseλ {

    /**
     * Ctor.
     */
    private EOposix$EOcloseλ() {
    }

    /**
     * Close the descriptor.
     *
     * @param self The atom, with its argument
     * @return Zero if the call worked, -1 if it failed
     */
    static Phi lambda(final Phi self) {
        final int descriptor = Expect.integer(
            "the 'descriptor' attribute", self.take("v🌵descriptor")
        );
        return Literal.number(CStdLib.INSTANCE.close(descriptor));
    }
}
