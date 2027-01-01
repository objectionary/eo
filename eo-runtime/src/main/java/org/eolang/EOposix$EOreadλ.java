/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
import com.sun.jna.*;
import org.eolang.posix.*;
import org.eolang.sys.*;
final class EOposix$EOreadλ {
    static Phi lambda(final Phi self) {
        final int z = Aid.natural(self.take("v🌵size")); final byte[] b = new byte[z]; final int c = Sys.C.read(Sys.i(self, "descriptor"), b, z); return Sys.ret("read-return", Sys.n(c), Literal.bytes(java.util.Arrays.copyOf(b, Math.max(c, 0))));
    }
}
