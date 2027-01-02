/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;
import org.eolang.posix.Status;
import org.eolang.sys.Cstring;

/**
 * What the atom "rename" of {@code posix} does.
 *
 * <p>It moves a file or a directory to another path, as {@code rename(2)}
 * does.</p>
 *
 * <p>If the call fails, the code is {@code -1} and the message says why. The
 * reason is read right after the call, before another native call can replace
 * it.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOrenameλ {

    /**
     * Ctor.
     */
    private EOposix$EOrenameλ() {
    }

    /**
     * Move the file.
     *
     * @param self The atom, with its arguments
     * @return A filled {@code posix.status-return}
     */
    static Phi lambda(final Phi self) {
        final String from = new Cstring(
            "the 'from' attribute", self.take("v🌵from")
        ).it();
        final String target = new Cstring(
            "the 'to' attribute", self.take("v🌵to")
        ).it();
        return Status.phi(CStdLib.INSTANCE.rename(from, target));
    }
}
