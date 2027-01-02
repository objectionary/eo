/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.sun.jna.Native;
import java.nio.charset.StandardCharsets;
import org.eolang.sys.Cstring;
import org.eolang.sys.Inaddr;
import org.eolang.sys.win32.Winsock;

/**
 * What the atom "inet-addr" of {@code win32} does.
 *
 * <p>It turns an IPv4 address in text into a number, as {@code inet_addr} of
 * Winsock does.</p>
 *
 * <p>The text goes to {@code ws2_32} and is not read here, because
 * {@code inet_addr} takes four forms, {@code a.b.c.d}, {@code a.b.c},
 * {@code a.b} and {@code a}, and reads every part as C does: octal after a
 * leading zero and hexadecimal after a leading {@code 0x}. So
 * {@code 010.1.1.1} is 8.1.1.1, as it is in POSIX (#7512).</p>
 *
 * <p>The function doesn't say what went wrong when it can't read the text, so
 * {@code WSAEINVAL} is put into the last error here.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOinet_addrλ {

    /**
     * Ctor.
     */
    private EOwin32$EOinet_addrλ() {
    }

    /**
     * Convert the address.
     *
     * @param self The atom, with its argument
     * @return The number, which is {@code win32.unresolved} if the text is no
     *  address
     */
    static Phi lambda(final Phi self) {
        final String address = new Cstring(
            "the 'address' attribute", self.take("v🌵address")
        ).it();
        final Inaddr converted = new Inaddr(
            address,
            Winsock.INSTANCE.inet_addr(Native.toByteArray(address, StandardCharsets.UTF_8))
        );
        if (converted.failed()) {
            Winsock.INSTANCE.WSASetLastError(Winsock.WSAEINVAL);
        }
        return Literal.number(converted.it());
    }
}
