/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * Short names for the drafts of atoms.
 *
 * <p>The drafts came from the prototype of the runtime. This class goes away
 * when the atoms are written properly.</p>
 *
 * @since 0.78.0
 */
final class Aid {
    static int integer(final Phi phi) { final double d = Dataized.number(phi); if (d != Math.rint(d) || d < Integer.MIN_VALUE || d > Integer.MAX_VALUE) { throw new ExFailure("must be an integer"); } return (int) d; }
    static int natural(final Phi phi) { final int i = integer(phi); if (i < 0) { throw new ExFailure("must be a positive integer"); } return i; }
    static byte[] shift(final byte[] a, final int bits) {
        final int n = a.length * 8; final byte[] r = new byte[a.length];
        for (int i = 0; i < n; ++i) { final int j = i - bits; if (j >= 0 && j < n && (a[j / 8] >> (7 - j % 8) & 1) == 1) { r[i / 8] |= (byte) (1 << (7 - i % 8)); } }
        return r;
    }
}
