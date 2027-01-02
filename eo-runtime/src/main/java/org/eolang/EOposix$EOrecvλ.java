/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;
import org.eolang.sys.Intake;

/**
 * What the atom "recv" of {@code posix} does.
 *
 * <p>It receives up to a given number of bytes from a socket, as
 * {@code recv(2)} does.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOrecvλ {

    /**
     * Ctor.
     */
    private EOposix$EOrecvλ() {
    }

    /**
     * Receive the bytes.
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
                final int flags = Expect.integer("the 'flags' attribute", self.take("v🌵flags"));
                return CStdLib.INSTANCE.recv(descriptor, buffer, size, flags);
            }
        ).it();
    }
}
