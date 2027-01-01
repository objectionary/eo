/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;

/**
 * What the atom "listen" of {@code posix} does.
 *
 * <p>It makes a socket wait for callers, as {@code listen(2)} does.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOlistenλ {

    /**
     * Ctor.
     */
    private EOposix$EOlistenλ() {
    }

    /**
     * Start to listen.
     *
     * @param self The atom, with its arguments
     * @return Zero if the call worked, -1 if it failed
     */
    static Phi lambda(final Phi self) {
        final int descriptor = Expect.integer(
            "the 'descriptor' attribute", self.take("v🌵descriptor")
        );
        final int backlog = Expect.integer("the 'backlog' attribute", self.take("v🌵backlog"));
        return Literal.number(CStdLib.INSTANCE.listen(descriptor, backlog));
    }
}
