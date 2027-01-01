/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.sys.win32.Msvcrt;

/**
 * What the atom "close" of {@code win32} does.
 *
 * <p>It gives a descriptor back, as {@code _close} of msvcrt does.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOcloseλ {

    /**
     * Ctor.
     */
    private EOwin32$EOcloseλ() {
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
        return Literal.number(Msvcrt.INSTANCE._close(descriptor));
    }
}
