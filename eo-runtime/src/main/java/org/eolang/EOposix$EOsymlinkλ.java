/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.CStdLib;
import org.eolang.posix.Status;
import org.eolang.sys.Cstring;

/**
 * What the atom "symlink" of {@code posix} does.
 *
 * <p>It makes a symbolic link at a path, which leads to the target, as
 * {@code symlink(2)} does.</p>
 *
 * <p>If the call fails, the code is {@code -1} and the message says why. The
 * reason is read right after the call, before another native call can replace
 * it.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOsymlinkλ {

    /**
     * Ctor.
     */
    private EOposix$EOsymlinkλ() {
    }

    /**
     * Make the link.
     *
     * @param self The atom, with its arguments
     * @return A filled {@code posix.status-return}
     */
    static Phi lambda(final Phi self) {
        final String target = new Cstring(
            "the 'target' attribute", self.take("v🌵target")
        ).it();
        final String path = new Cstring(
            "the 'linkpath' attribute", self.take("v🌵linkpath")
        ).it();
        return Status.phi(CStdLib.INSTANCE.symlink(target, path));
    }
}
