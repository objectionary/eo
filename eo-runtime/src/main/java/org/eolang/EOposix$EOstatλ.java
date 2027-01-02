/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;
import org.eolang.posix.Stat;
import org.eolang.sys.Cstring;

/**
 * What the atom "stat" of {@code posix} does.
 *
 * <p>It tells the mode bits and the size of the file at a path, as
 * {@code stat(2)} does. If the path is a symbolic link, it is about the file
 * the link leads to.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOstatλ {

    /**
     * Ctor.
     */
    private EOposix$EOstatλ() {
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
        return new Stat(path, CStdLib.INSTANCE::stat).it();
    }
}
