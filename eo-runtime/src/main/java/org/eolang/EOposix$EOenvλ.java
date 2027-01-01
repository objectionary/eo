/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
import com.sun.jna.*;
import org.eolang.posix.*;
import org.eolang.sys.*;
final class EOposix$EOenvλ {
    static Phi lambda(final Phi self) {
        final String e = Sys.C.getenv(Sys.s(self, "name")); return Sys.ret("env-return", Literal.bool(e != null), Literal.text(e == null ? "" : e));
    }
}
