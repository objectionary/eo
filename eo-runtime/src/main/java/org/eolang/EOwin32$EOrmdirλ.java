/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.WString;
import org.eolang.sys.Cstring;
import org.eolang.sys.win32.Msvcrt;
import org.eolang.sys.win32.Status;

/**
 * What the atom "rmdir" of {@code win32} does.
 *
 * <p>It removes an empty directory, as {@code _wrmdir} of msvcrt does.</p>
 *
 * <p>If the call fails, the code is {@code -1} and the message says why. The
 * reason is read right after the call, before another native call can replace
 * it.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOrmdirλ {

    /**
     * Ctor.
     */
    private EOwin32$EOrmdirλ() {
    }

    /**
     * Remove the directory.
     *
     * @param self The atom, with its argument
     * @return A filled {@code win32.status-return}
     */
    static Phi lambda(final Phi self) {
        final WString path = new WString(
            new Cstring("the 'pathname' attribute", self.take("v🌵pathname")).it()
        );
        return Status.phi(Msvcrt.INSTANCE._wrmdir(path));
    }
}
