/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
import com.sun.jna.*;
import org.eolang.posix.*;
import org.eolang.sys.*;
final class EOposix$EOopendirλ {
    static Phi lambda(final Phi self) {
        final Pointer p = Sys.C.opendir(Sys.s(self, "pathname")); return Sys.status(p == null ? -1 : Handles.INSTANCE.add(p));
    }
}
