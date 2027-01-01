/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
final class EOchunk$EOwriteλ {
    static Phi lambda(final Phi self) {
        final int id = Aid.natural(self.take("ρ").take("id")); final int off = Aid.natural(self.take("v🌵offset")); final byte[] d = Dataized.bytes(self.take("v🌵data"));
        Heaps.INSTANCE.write(id, off, d); return Literal.bytes(d);
    }
}
