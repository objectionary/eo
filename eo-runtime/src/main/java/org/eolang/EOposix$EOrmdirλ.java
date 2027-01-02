/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;
import org.eolang.posix.Status;
import org.eolang.sys.Cstring;

/**
 * What the atom "rmdir" of {@code posix} does.
 *
 * <p>It removes an empty directory, as {@code rmdir(2)} does.</p>
 *
 * <p>If the call fails, the code is {@code -1} and the message says why. The
 * reason is read right after the call, before another native call can replace
 * it.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOrmdirλ {

    /**
     * Ctor.
     */
    private EOposix$EOrmdirλ() {
    }

    /**
     * Remove the directory.
     *
     * @param self The atom, with its argument
     * @return A filled {@code posix.status-return}
     */
    static Phi lambda(final Phi self) {
        final String path = new Cstring(
            "the 'pathname' attribute", self.take("v🌵pathname")
        ).it();
        return Status.phi(CStdLib.INSTANCE.rmdir(path));
    }
}
