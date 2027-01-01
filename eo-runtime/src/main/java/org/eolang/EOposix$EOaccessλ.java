/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;
import org.eolang.sys.Cstring;

/**
 * What the atom "access" of {@code posix} does.
 *
 * <p>It tells whether a path is reachable under a given mode, as
 * {@code access(2)} does.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOaccessλ {

    /**
     * Ctor.
     */
    private EOposix$EOaccessλ() {
    }

    /**
     * Check the path.
     *
     * @param self The atom, with its arguments
     * @return Zero if the path is reachable, -1 if it is not
     */
    static Phi lambda(final Phi self) {
        final String path = new Cstring(
            "the 'pathname' attribute", self.take("v🌵pathname")
        ).it();
        final int mode = Expect.integer("the 'mode' attribute", self.take("v🌵mode"));
        return Literal.number(CStdLib.INSTANCE.access(path, mode));
    }
}
