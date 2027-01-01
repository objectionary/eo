/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.WString;
import org.eolang.sys.Cstring;
import org.eolang.sys.win32.Msvcrt;

/**
 * What the atom "access" of {@code win32} does.
 *
 * <p>It tells whether a path is reachable under a given mode, as
 * {@code _waccess} of msvcrt does.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOaccessλ {

    /**
     * Ctor.
     */
    private EOwin32$EOaccessλ() {
    }

    /**
     * Check the path.
     *
     * @param self The atom, with its arguments
     * @return Zero if the path is reachable, -1 if it is not
     */
    static Phi lambda(final Phi self) {
        final WString path = new WString(
            new Cstring("the 'pathname' attribute", self.take("v🌵pathname")).it()
        );
        final int mode = Expect.integer("the 'mode' attribute", self.take("v🌵mode"));
        return Literal.number(Msvcrt.INSTANCE._waccess(path, mode));
    }
}
