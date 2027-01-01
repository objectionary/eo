/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
import com.sun.jna.*;
import org.eolang.posix.*;
import org.eolang.sys.*;
final class EOposix$EOwriteλ {
    static Phi lambda(final Phi self) {
        final byte[] b = Sys.portion(self); return Sys.n(Sys.C.write(Sys.i(self, "descriptor"), b, b.length));
    }
}
