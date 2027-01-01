/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
final class EOchunk$EOreadλ {
    static Phi lambda(final Phi self) {
        final int id = Aid.natural(self.take("ρ").take("id")); final int off = Aid.natural(self.take("v🌵offset")); final int len = Aid.natural(self.take("v🌵length"));
        final Fetched f = Heaps.INSTANCE.fetched(id, off, len);
        if (f.bytes().isPresent()) { return Literal.bytes(f.bytes().get()); }
        return self.take("v🌵cant-read").with(0, Literal.text(String.format("Can't read '%d' bytes from offset '%d', because only '%d' are allocated", len, off, f.size())));
    }
}
