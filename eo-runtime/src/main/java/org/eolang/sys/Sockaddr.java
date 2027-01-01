/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

package org.eolang.sys;

import com.sun.jna.Platform;
import com.sun.jna.Structure;
import org.eolang.BytesOf;
import org.eolang.Dataized;
import org.eolang.Phi;

/**
 * A {@code sockaddr_in} laid out the way the running platform lays it out.
 *
 * <p>Linux and Windows open it with a two-byte family, macOS and the BSDs
 * with a one-byte length and a one-byte family, and a caller of {@code bind},
 * {@code connect} or {@code accept} wants whichever the kernel reads.</p>
 *
 * @since 0.64.0
 */
public final class Sockaddr {

    /**
     * The EO object holding the address.
     */
    private final Phi origin;

    /**
     * Ctor.
     *
     * @param phi The EO object holding the address
     */
    public Sockaddr(final Phi phi) {
        this.origin = phi;
    }

    /**
     * The struct itself.
     *
     * @return The structure, in the layout of the platform
     */
    public Structure it() {
        final short family = this.field("family").asNumber(Short.class);
        final short port = this.field("port").asNumber(Short.class);
        final int addr = this.field("address").asNumber(Integer.class);
        final byte[] zero = this.field("padding").take();
        final Structure found;
        if (Platform.isMac()) {
            found = new MacSockaddrIn(family, port, addr, zero);
        } else {
            found = new SockaddrIn(family, port, addr, zero);
        }
        return found;
    }

    private BytesOf field(final String name) {
        return new BytesOf(Dataized.bytes(this.origin.take(name)));
    }
}
