/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Pointer;
import org.eolang.posix.CStdLib;
import org.eolang.posix.Status;
import org.eolang.sys.Cstring;
import org.eolang.sys.Handles;

/**
 * What the atom "opendir" of {@code posix} does.
 *
 * <p>It opens a directory for reading, as {@code opendir(3)} does.</p>
 *
 * <p>The call gives a pointer, and EO has no safe place for one. So
 * {@link Handles} keeps it, and the code is the number it is kept under. If
 * the directory can't be opened, the pointer is {@code NULL}, the code is
 * {@code -1} and the message says why. The reason is read before another
 * native call can replace it.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOopendirλ {

    /**
     * Ctor.
     */
    private EOposix$EOopendirλ() {
    }

    /**
     * Open the directory.
     *
     * @param self The atom, with its argument
     * @return A filled {@code posix.status-return}
     */
    static Phi lambda(final Phi self) {
        final String path = new Cstring(
            "the 'pathname' attribute", self.take("v🌵pathname")
        ).it();
        final Pointer stream = CStdLib.INSTANCE.opendir(path);
        final int code;
        if (stream == null) {
            code = -1;
        } else {
            code = Handles.INSTANCE.add(stream);
        }
        return Status.phi(code);
    }
}
