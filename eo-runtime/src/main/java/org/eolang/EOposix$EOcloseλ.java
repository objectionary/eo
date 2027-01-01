/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
import com.sun.jna.*;
import org.eolang.posix.*;
import org.eolang.sys.*;
final class EOposix$EOcloseλ {
    static Phi lambda(final Phi self) {
        return Sys.n(Sys.C.close(Sys.i(self, "descriptor")));
    }
}
