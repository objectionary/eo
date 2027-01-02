/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Platform;
import com.sun.jna.Pointer;
import org.eolang.posix.CStdLib;
import org.eolang.sys.Handles;

/**
 * What the atom "readdir" of {@code posix} does.
 *
 * <p>It takes the next entry out of an open directory, as {@code readdir(3)}
 * does.</p>
 *
 * <p>The name of the entry comes with the code {@code 0}. When there are no
 * more entries, the code is {@code -1} and the name is an empty text, and EO
 * reads until it sees that.</p>
 *
 * <p>Only the name is read out of {@code struct dirent}, because the fields in
 * front of it are not the same everywhere. Linux has the inode, the offset,
 * the length of the record and the type there, which take 19 bytes. macOS has
 * the length of the name too, which makes 21.</p>
 *
 * <p>The name is taken as bytes, up to the first zero, and not as a text. A
 * file system accepts any bytes in a name. If they are not UTF-8, a text has
 * other characters in their place, and then it is not the name of this file
 * any more (#9049).</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOreaddirλ {

    /**
     * Where the name starts in {@code struct dirent}.
     */
    private static final long NAME;

    static {
        if (Platform.isMac()) {
            NAME = 21L;
        } else {
            NAME = 19L;
        }
    }

    /**
     * Ctor.
     */
    private EOposix$EOreaddirλ() {
    }

    /**
     * Read the next entry.
     *
     * @param self The atom, with its argument
     * @return A filled {@code posix.dir-return}
     */
    static Phi lambda(final Phi self) {
        final Pointer stream = Handles.INSTANCE.get(
            "the 'dirp' attribute",
            Expect.integer("the 'dirp' attribute", self.take("v🌵dirp"))
        );
        final Pointer entry = CStdLib.INSTANCE.readdir(stream);
        final int code;
        final byte[] name;
        if (entry == null) {
            code = -1;
            name = new byte[0];
        } else {
            code = 0;
            name = entry.getByteArray(
                EOposix$EOreaddirλ.NAME,
                (int) entry.indexOf(EOposix$EOreaddirλ.NAME, (byte) 0)
            );
        }
        return Phi.Φ.take("posix").take("dir-return")
            .with(0, Literal.number(code))
            .with(1, Phi.Φ.take("string").with(0, Literal.bytes(name)));
    }
}
