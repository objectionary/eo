/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "write" of a chunk of memory does.
 *
 * <p>This is the only part of the atom that a person writes. Its voids and its
 * parent are known from EO, so they are in {@code EOchunk$EOwrite}.</p>
 *
 * @since 0.78.0
 */
final class EOchunk$EOwriteλ {

    private EOchunk$EOwriteλ() {
    }

    /**
     * Write the data into the chunk.
     *
     * @param self The atom, with its parent and its arguments
     * @return The data that was written
     */
    static Phi lambda(final Phi self) {
        final int identifier = Expect.natural(
            "the 'id' attribute", self.take("ρ").take("id")
        );
        final int offset = Expect.natural("the 'offset' attribute", self.take("v🌵offset"));
        final byte[] data = Dataized.bytes(self.take("v🌵data"));
        Heaps.INSTANCE.write(identifier, offset, data);
        return Literal.bytes(data);
    }
}
