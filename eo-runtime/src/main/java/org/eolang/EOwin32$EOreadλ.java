/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.sys.Intake;
import org.eolang.sys.win32.Msvcrt;

/**
 * What the atom "read" of {@code win32} does.
 *
 * <p>It reads up to a given number of bytes from a descriptor, as
 * {@code _read} of msvcrt does.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOreadλ {

    /**
     * Ctor.
     */
    private EOwin32$EOreadλ() {
    }

    /**
     * Read the bytes.
     *
     * @param self The atom, with its arguments
     * @return A filled {@code win32.read-return}
     */
    static Phi lambda(final Phi self) {
        return new Intake(
            self.take("v🌵size"),
            Phi.Φ.take("win32").take("read-return"),
            (buffer, size) -> {
                final int descriptor = Expect.integer(
                    "the 'descriptor' attribute", self.take("v🌵descriptor")
                );
                return Msvcrt.INSTANCE._read(descriptor, buffer, size);
            }
        ).it();
    }
}
