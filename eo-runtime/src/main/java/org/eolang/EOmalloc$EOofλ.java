/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;
final class EOmalloc$EOofλ {
    static Phi lambda(final Phi self) {
        return Heaps.INSTANCE.malloc(Aid.natural(self.take("v🌵size")), id -> Literal.bytes(Dataized.bytes(self.take("v🌵scope").with(0, Phi.Φ.take("chunk").with(0, Literal.number(id))))));
    }
}
