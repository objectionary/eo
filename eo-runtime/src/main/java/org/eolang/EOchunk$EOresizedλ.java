/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "resized" of a chunk of memory does.
 *
 * <p>This is the only part of the atom that a person writes. Its void and its
 * parent are known from EO, so they are in {@code EOchunk$EOresized}.</p>
 *
 * @since 0.78.0
 */
final class EOchunk$EOresizedλ {

    private EOchunk$EOresizedλ() {
    }

    /**
     * Give the chunk another size and keep as many of its bytes as fit.
     *
     * @param self The atom, with its parent and its argument
     * @return The same chunk
     */
    static Phi lambda(final Phi self) {
        final Phi chunk = self.take("ρ");
        Heaps.INSTANCE.resize(
            Expect.natural("the 'id' attribute", chunk.take("id")),
            Expect.natural("the 'capacity' attribute", self.take("v🌵capacity"))
        );
        return chunk;
    }
}
