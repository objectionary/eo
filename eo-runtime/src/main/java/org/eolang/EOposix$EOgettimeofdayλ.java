/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
import com.sun.jna.*;
import org.eolang.posix.*;
import org.eolang.sys.*;
final class EOposix$EOgettimeofdayλ {
    static Phi lambda(final Phi self) {
        final Timeval t = new Timeval(); final int c = Sys.C.gettimeofday(t, null); return Sys.ret("time-return", Sys.n(c), Sys.n(t.sec.longValue()), Sys.n(t.usec.longValue()));
    }
}
