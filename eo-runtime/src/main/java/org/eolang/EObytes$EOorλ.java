/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "or" of bytes does.
 *
 * <p>This is the only part of the atom that a person writes. Its voids and its
 * parent are known from EO, so they are in {@code EObytes$EOor}.</p>
 *
 * @since 0.78.0
 */
final class EObytes$EOorλ {

    private EObytes$EOorλ() {
    }

    /**
     * Join the bytes with the argument, bit by bit, with OR.
     *
     * @param self The atom, with its parent and its argument
     * @return The bytes, as many as each of the two has
     */
    static Phi lambda(final Phi self) {
        return Literal.bytes(
            Bits.or(
                Dataized.bytes(self.take("ρ")),
                Dataized.bytes(self.take("v🌵b"))
            )
        );
    }
}
