/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
final class EObytes$EOconcatλ {
    static Phi lambda(final Phi self) {
        final byte[] a = Dataized.bytes(self.take("ρ")); final byte[] b = Dataized.bytes(self.take("v🌵b")); final byte[] r = java.util.Arrays.copyOf(a, a.length + b.length);
        System.arraycopy(b, 0, r, a.length, b.length); return Literal.bytes(r);
    }
}
