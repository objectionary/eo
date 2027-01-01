/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
final class EObytes$EOandλ {
    static Phi lambda(final Phi self) {
        final byte[] a = Dataized.bytes(self.take("ρ")); final byte[] b = Dataized.bytes(self.take("v🌵b")); final byte[] r = new byte[Math.max(a.length, b.length)];
        if (a.length != b.length) { throw new ExFailure("and: different sizes"); }
        for (int i = 0; i < r.length; ++i) { r[i] = (byte) (a[i] & b[i]); } return Literal.bytes(r);
    }
}
