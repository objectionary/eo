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
 * What the atom "rename" of {@code win32} does.
 *
 * <p>It moves a file or a directory to another path, as {@code _wrename} of
 * msvcrt does.</p>
 *
 * <p>If the call fails, the code is {@code -1} and the message says why. The
 * reason is read right after the call, before another native call can replace
 * it.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOrenameλ {

    /**
     * Ctor.
     */
    private EOwin32$EOrenameλ() {
    }

    /**
     * Move the file.
     *
     * @param self The atom, with its arguments
     * @return A filled {@code win32.status-return}
     */
    static Phi lambda(final Phi self) {
        final WString from = new WString(
            new Cstring("the 'from' attribute", self.take("v🌵from")).it()
        );
        final WString target = new WString(
            new Cstring("the 'to' attribute", self.take("v🌵to")).it()
        );
        return Status.phi(Msvcrt.INSTANCE._wrename(from, target));
    }
}
