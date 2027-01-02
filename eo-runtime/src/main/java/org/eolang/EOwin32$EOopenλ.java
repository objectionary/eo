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
 * What the atom "open" of {@code win32} does.
 *
 * <p>It opens a file with the given flags, as {@code _wopen} of msvcrt does.
 * If the flags ask to create the file, it gets the given permission bits.</p>
 *
 * <p>The code is the descriptor of the file. If the call fails, the code is
 * {@code -1} and the message says why. The reason is read right after the
 * call, before another native call can replace it.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOopenλ {

    /**
     * Ctor.
     */
    private EOwin32$EOopenλ() {
    }

    /**
     * Open the file.
     *
     * @param self The atom, with its arguments
     * @return A filled {@code win32.status-return}
     */
    static Phi lambda(final Phi self) {
        final WString path = new WString(
            new Cstring("the 'pathname' attribute", self.take("v🌵pathname")).it()
        );
        final int flags = Expect.integer("the 'flags' attribute", self.take("v🌵flags"));
        final int mode = Expect.integer("the 'mode' attribute", self.take("v🌵mode"));
        return Status.phi(Msvcrt.INSTANCE._wopen(path, flags, mode));
    }
}
