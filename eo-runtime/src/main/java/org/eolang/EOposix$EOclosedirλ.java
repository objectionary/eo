/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Pointer;
import org.eolang.posix.CStdLib;
import org.eolang.posix.Status;
import org.eolang.sys.Handles;

/**
 * What the atom "closedir" of {@code posix} does.
 *
 * <p>It closes an open directory, as {@code closedir(3)} does.</p>
 *
 * <p>If the call fails, the code is {@code -1} and the message says why. The
 * reason is read right after the call, before another native call can replace
 * it.</p>
 *
 * <p>{@link Handles} forgets the directory first, so its number means nothing
 * any more, and closing it twice is refused before it reaches libc.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOclosedirλ {

    /**
     * Ctor.
     */
    private EOposix$EOclosedirλ() {
    }

    /**
     * Close the directory.
     *
     * @param self The atom, with its argument
     * @return A filled {@code posix.status-return}
     */
    static Phi lambda(final Phi self) {
        final Pointer stream = Handles.INSTANCE.remove(
            "the 'dirp' attribute",
            Expect.integer("the 'dirp' attribute", self.take("v🌵dirp"))
        );
        return Status.phi(CStdLib.INSTANCE.closedir(stream));
    }
}
