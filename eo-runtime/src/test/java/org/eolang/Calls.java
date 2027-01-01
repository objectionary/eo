/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.nio.file.Path;
import java.util.List;

/**
 * Calls of the operating system, made by the atoms of one platform.
 *
 * @since 0.78.0
 */
final class Calls {

    /**
     * The name of the platform.
     */
    private final String platform;

    /**
     * Ctor.
     *
     * @param platform The name of the platform
     */
    Calls(final String platform) {
        this.platform = platform;
    }

    /**
     * The call, which is made every time it is read.
     *
     * @param name The name of the call
     * @param args Its arguments
     * @return The atom with the arguments
     */
    Phi phi(final String name, final Phi... args) {
        Phi atom = Phi.Φ.take(this.platform).take(name);
        for (int pos = 0; pos < args.length; ++pos) {
            atom = atom.with(pos, args[pos]);
        }
        return atom;
    }

    /**
     * Make the call and keep the number it gives.
     *
     * @param name The name of the call
     * @param args Its arguments
     * @return The number, which makes no call when it is read
     */
    Phi number(final String name, final Phi... args) {
        return Literal.number(Dataized.number(this.phi(name, args)));
    }

    /**
     * Make a call that has to work, so that a test does not wait for what
     * never comes.
     *
     * @param name The name of the call
     * @param args Its arguments
     * @return The number it gives
     */
    Phi must(final String name, final Phi... args) {
        final Phi code = this.number(name, args);
        if (Dataized.number(code) < 0.0) {
            throw new IllegalStateException(
                String.format("The call of %s.%s failed", this.platform, name)
            );
        }
        return code;
    }

    /**
     * Open a file that exists.
     *
     * @param path The path of the file
     * @param flags Zero to read it, one to write it
     * @return Its descriptor
     */
    Phi opened(final Path path, final int flags) {
        return Literal.number(
            Dataized.number(
                this.phi(
                    "open",
                    Literal.text(path.toString()),
                    Literal.number(flags),
                    Literal.number(0)
                ).take("code")
            )
        );
    }

    /**
     * Open a TCP socket.
     *
     * @return The number of the socket
     */
    Phi socket() {
        return this.must("sock", Literal.number(2), Literal.number(1), Literal.number(6));
    }

    /**
     * The address of a port at 127.0.0.1.
     *
     * @param port The port
     * @return The {@code sockaddr-in}, which takes 16 bytes
     */
    Phi address(final int port) {
        return this.phi(
            "sockaddr-in",
            Literal.bytes(new byte[] {0, 2}),
            Literal.bytes(new byte[] {(byte) port, (byte) (port >> 8)}),
            Literal.bytes(new byte[] {1, 0, 0, 127})
        );
    }

    /**
     * Connect two sockets to each other.
     *
     * @param port The port to do it at
     * @return The socket that listens, the one that connected and the one that
     *  was accepted
     */
    List<Phi> sockets(final int port) {
        final Phi server = this.socket();
        final Phi client = this.socket();
        final Phi address = this.address(port);
        final Phi length = Literal.number(16);
        this.must("bind", server, address, length);
        this.must("listen", server, Literal.number(3));
        this.must("connect", client, address, length);
        return List.of(server, client, this.must("accept", server, address, length));
    }
}
