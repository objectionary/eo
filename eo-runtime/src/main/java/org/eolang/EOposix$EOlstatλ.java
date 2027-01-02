/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;
import org.eolang.posix.Stat;
import org.eolang.sys.Cstring;

/**
 * What the atom "lstat" of {@code posix} does.
 *
 * <p>It tells the mode bits and the size of the file at a path, as
 * {@code lstat(2)} does. A symbolic link is seen as itself, and not as the
 * file it leads to.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOlstatλ {

    /**
     * Ctor.
     */
    private EOposix$EOlstatλ() {
    }

    /**
     * Read the status.
     *
     * @param self The atom, with its argument
     * @return A filled {@code posix.stat-return}
     */
    static Phi lambda(final Phi self) {
        final String path = new Cstring(
            "the 'pathname' attribute", self.take("v🌵pathname")
        ).it();
        return new Stat(path, CStdLib.INSTANCE::lstat).it();
    }
}
