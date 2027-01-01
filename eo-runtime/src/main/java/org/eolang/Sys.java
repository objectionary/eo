/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
import com.sun.jna.Native; import org.eolang.posix.*;

/**
 * Short names for the drafts of system calls.
 *
 * <p>The drafts came from the prototype of the runtime. This class goes away
 * when the atoms are written properly.</p>
 *
 * @since 0.78.0
 */
final class Sys {
    static final CStdLib C = CStdLib.INSTANCE;
    static int i(final Phi self, final String v) { return Aid.integer(self.take("v🌵" + v)); }
    static String s(final Phi self, final String v) { final String t = new String(Dataized.bytes(self.take("v🌵" + v)), java.nio.charset.StandardCharsets.UTF_8); if (t.indexOf('\0') >= 0) { throw new ExFailure("must not contain the NUL character"); } return t; }
    static Phi n(final double d) { return Literal.number(d); }
    static Phi err(final int code) { return Literal.text(code == -1 ? new Strerror(Native.getLastError()).it() : ""); }
    static Phi ret(final String name, final Phi... args) { Phi r = Phi.Φ.take("posix").take(name); for (int k = 0; k < args.length; ++k) { r = r.with(k, args[k]); } return r; }
    static Phi status(final int code) { return ret("status-return", n(code), err(code)); }
    static byte[] portion(final Phi self) { final byte[] b = Dataized.bytes(self.take("v🌵payload")); final int c = i(self, "size"); if (c > b.length || c < 0) { throw new ExFailure("Can't take %d bytes from a buffer of only %d bytes", c, b.length); } return java.util.Arrays.copyOf(b, c); }
}
