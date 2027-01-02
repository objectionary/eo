/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "and" of bytes does.
 *
 * <p>This is the only part of the atom that a person writes. Its voids and its
 * parent are known from EO, so they are in {@code EObytes$EOand}.</p>
 *
 * @since 0.78.0
 */
final class EObytes$EOandλ {

    private EObytes$EOandλ() {
    }

    /**
     * Join the bytes with the argument, bit by bit, with AND.
     *
     * @param self The atom, with its parent and its argument
     * @return The bytes, as many as each of the two has
     */
    static Phi lambda(final Phi self) {
        return Literal.bytes(
            Bits.and(
                Dataized.bytes(self.take("ρ")),
                Dataized.bytes(self.take("v🌵b"))
            )
        );
    }
}
