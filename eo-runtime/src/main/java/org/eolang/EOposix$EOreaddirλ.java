/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
import com.sun.jna.*;
import org.eolang.posix.*;
import org.eolang.sys.*;
final class EOposix$EOreaddirλ {
    static Phi lambda(final Phi self) {
        final Pointer e = Sys.C.readdir(Handles.INSTANCE.get("dirp", Sys.i(self, "dirp"))); if (e == null) { return Sys.ret("dir-return", Sys.n(-1), Literal.text("")); } final long at = Platform.isMac() ? 21L : 19L; int l = 0; while (e.getByte(at + l) != 0) { ++l; } return Sys.ret("dir-return", Sys.n(0), Phi.Φ.take("string").with(0, Literal.bytes(e.getByteArray(at, l))));
    }
}
