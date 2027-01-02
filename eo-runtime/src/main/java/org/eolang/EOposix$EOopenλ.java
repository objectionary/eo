/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;
import org.eolang.posix.Status;
import org.eolang.sys.Cstring;

/**
 * What the atom "open" of {@code posix} does.
 *
 * <p>It opens a file with the given flags, as {@code open(2)} does. If the
 * flags ask to create the file, it gets the given permission bits.</p>
 *
 * <p>The code is the descriptor of the file. If the call fails, the code is
 * {@code -1} and the message says why. The reason is read right after the
 * call, before another native call can replace it.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOopenλ {

    /**
     * Ctor.
     */
    private EOposix$EOopenλ() {
    }

    /**
     * Open the file.
     *
     * @param self The atom, with its arguments
     * @return A filled {@code posix.status-return}
     */
    static Phi lambda(final Phi self) {
        final String path = new Cstring(
            "the 'pathname' attribute", self.take("v🌵pathname")
        ).it();
        final int flags = Expect.integer("the 'flags' attribute", self.take("v🌵flags"));
        final int mode = Expect.integer("the 'mode' attribute", self.take("v🌵mode"));
        return Status.phi(CStdLib.INSTANCE.open(path, flags, mode));
    }
}
