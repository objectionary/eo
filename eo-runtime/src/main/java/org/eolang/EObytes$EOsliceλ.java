/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
final class EObytes$EOsliceλ {
    static Phi lambda(final Phi self) {
        final byte[] a = Dataized.bytes(self.take("ρ")); final int start = Aid.natural(self.take("v🌵start")); final int len = Aid.natural(self.take("v🌵len"));
        if ((long) start + len <= a.length) { return Literal.bytes(java.util.Arrays.copyOfRange(a, start, start + len)); }
        return self.take("v🌵cant-slice").with(0, Literal.text(String.format("cannot slice '%d' bytes from offset '%d' of bytes of size %d", len, start, a.length)));
    }
}
