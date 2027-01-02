/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "size" of a chunk of memory does.
 *
 * <p>This is the only part of the atom that a person writes. Its parent is known
 * from EO, so it is in {@code EOchunk$EOsize}.</p>
 *
 * @since 0.78.0
 */
final class EOchunk$EOsizeλ {

    private EOchunk$EOsizeλ() {
    }

    /**
     * Count the bytes of the chunk.
     *
     * @param self The atom, with its parent
     * @return How many bytes are allocated
     */
    static Phi lambda(final Phi self) {
        return Literal.number(
            Heaps.INSTANCE.size(
                Expect.natural("the 'id' attribute", self.take("ρ").take("id"))
            )
        );
    }
}
