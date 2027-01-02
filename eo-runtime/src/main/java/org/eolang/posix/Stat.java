/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.posix;

import com.sun.jna.Structure;
import java.util.function.ToIntBiFunction;
import org.eolang.Literal;
import org.eolang.Phi;

/**
 * The status of one file, as a {@code posix.stat-return}.
 *
 * <p>Fills a {@code struct stat} for the file at the given path, through
 * {@code stat} or through {@code lstat} when a symbolic link has to be seen as
 * itself, and hands the code, the reason the call failed, the mode bits and
 * the byte size to EO in one object. Linux x86-64, Linux aarch64 and macOS
 * lay that struct out differently, so each keeps its own {@link FileStat};
 * the divergence is spelled out rather than papered over.</p>
 *
 * @since 0.57.0
 */
public final class Stat {

    /**
     * The path of the file.
     */
    private final String path;

    /**
     * The C function filling the struct, either following a symbolic link or
     * reporting the link itself.
     */
    private final ToIntBiFunction<String, Structure> call;

    /**
     * Ctor.
     *
     * @param path The path of the file
     * @param call The C function filling the struct
     */
    public Stat(final String path, final ToIntBiFunction<String, Structure> call) {
        this.path = path;
        this.call = call;
    }

    /**
     * The status, filled.
     *
     * @return A filled {@code posix.stat-return}
     */
    public Phi it() {
        final FileStat info = new StatLayout().stat(this.path);
        final int code = this.call.applyAsInt(this.path, (Structure) info);
        final Phi reason = new Errno(code).get();
        return Phi.Φ.take("posix").take("stat-return")
            .with(0, Literal.number(code))
            .with(1, reason)
            .with(2, Literal.number(info.mode()))
            .with(3, Literal.number(info.length()));
    }

    /**
     * A file's status, exposing the two fields EO reads no matter how the
     * platform's {@code struct stat} is laid out.
     *
     * @since 0.64.0
     */
    public interface FileStat {

        /**
         * File mode bits, carrying the type and permissions.
         *
         * @return Mode bits, masked to sixteen bits
         */
        long mode();

        /**
         * File size.
         *
         * @return Size in bytes
         */
        long length();
    }
}
