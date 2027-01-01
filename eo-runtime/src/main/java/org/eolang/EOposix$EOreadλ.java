/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;
import org.eolang.sys.Intake;

/**
 * What the atom "read" of {@code posix} does.
 *
 * <p>It reads up to a given number of bytes from a descriptor, as
 * {@code read(2)} does.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOreadλ {

    /**
     * Ctor.
     */
    private EOposix$EOreadλ() {
    }

    /**
     * Read the bytes.
     *
     * @param self The atom, with its arguments
     * @return A filled {@code posix.read-return}
     */
    static Phi lambda(final Phi self) {
        return new Intake(
            self.take("v🌵size"),
            Phi.Φ.take("posix").take("read-return"),
            (buffer, size) -> {
                final int descriptor = Expect.integer(
                    "the 'descriptor' attribute", self.take("v🌵descriptor")
                );
                return CStdLib.INSTANCE.read(descriptor, buffer, size);
            }
        ).it();
    }
}
