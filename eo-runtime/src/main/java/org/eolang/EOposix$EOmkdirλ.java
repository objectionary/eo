/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;
import org.eolang.posix.Status;
import org.eolang.sys.Cstring;

/**
 * What the atom "mkdir" of {@code posix} does.
 *
 * <p>It makes a directory with the given permission bits, as {@code mkdir(2)}
 * does.</p>
 *
 * <p>If the call fails, the code is {@code -1} and the message says why. The
 * reason is read right after the call, before another native call can replace
 * it.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOmkdirλ {

    /**
     * Ctor.
     */
    private EOposix$EOmkdirλ() {
    }

    /**
     * Make the directory.
     *
     * @param self The atom, with its arguments
     * @return A filled {@code posix.status-return}
     */
    static Phi lambda(final Phi self) {
        final String path = new Cstring(
            "the 'pathname' attribute", self.take("v🌵pathname")
        ).it();
        final int mode = Expect.integer("the 'mode' attribute", self.take("v🌵mode"));
        return Status.phi(CStdLib.INSTANCE.mkdir(path, mode));
    }
}
