/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
import com.sun.jna.*;
import org.eolang.posix.*;
import org.eolang.sys.*;
final class EOposix$EOrenameλ {
    static Phi lambda(final Phi self) {
        return Sys.status(Sys.C.rename(Sys.s(self, "from"), Sys.s(self, "to")));
    }
}
