/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
final class EObytes$EOnotλ {
    static Phi lambda(final Phi self) {
        final byte[] r = Dataized.bytes(self.take("ρ")); for (int i = 0; i < r.length; ++i) { r[i] = (byte) ~r[i]; } return Literal.bytes(r);
    }
}
