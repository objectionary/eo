/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.sys.win32.WSAData;
import org.eolang.sys.win32.Winsock;

/**
 * What the atom "wsa-startup" of {@code win32} does.
 *
 * <p>It gets the sockets of Windows ready, as {@code WSAStartup} of Winsock
 * does.</p>
 *
 * <p>The call also tells about the library it found. Nothing in EO asks for
 * that, so it is dropped: a caller only needs to know whether the version it
 * named is there, and the code says so.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOwsa_startupλ {

    /**
     * Ctor.
     */
    private EOwin32$EOwsa_startupλ() {
    }

    /**
     * Start using Winsock.
     *
     * @param self The atom, with its argument
     * @return Zero if the call worked, the code of the error if it failed
     */
    static Phi lambda(final Phi self) {
        final short version = new BytesOf(
            Dataized.bytes(self.take("v🌵version"))
        ).asNumber(Short.class);
        return Literal.number(Winsock.INSTANCE.WSAStartup(version, new WSAData()));
    }
}
