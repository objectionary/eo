/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Native;
import org.eolang.posix.CStdLib;
import org.eolang.sys.Cstring;
import org.eolang.sys.Inaddr;

/**
 * What the atom "inet-addr" of {@code posix} does.
 *
 * <p>It turns an IPv4 address in text into a number, as {@code inet_addr(3)}
 * does.</p>
 *
 * <p>The function leaves {@code errno} as it was when it can't read the text.
 * So {@code EINVAL} is put there here, or the program would read what an
 * earlier call, which has nothing to do with it, left behind.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOinet_addrλ {

    /**
     * Ctor.
     */
    private EOposix$EOinet_addrλ() {
    }

    /**
     * Convert the address.
     *
     * @param self The atom, with its argument
     * @return The number, which is {@code posix.unresolved} if the text is no
     *  address
     */
    static Phi lambda(final Phi self) {
        final String address = new Cstring(
            "the 'address' attribute", self.take("v🌵address")
        ).it();
        final Inaddr converted = new Inaddr(address, CStdLib.INSTANCE.inet_addr(address));
        if (converted.failed()) {
            Native.setLastError(CStdLib.EINVAL);
        }
        return Literal.number(converted.it());
    }
}
