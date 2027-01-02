/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "right" of bytes does.
 *
 * <p>This is the only part of the atom that a person writes. Its voids and its
 * parent are known from EO, so they are in {@code EObytes$EOright}.</p>
 *
 * @since 0.78.0
 */
final class EObytes$EOrightλ {

    private EObytes$EOrightλ() {
    }

    /**
     * Shift all bits to the right and fill the empty place with zeros.
     *
     * @param self The atom, with its parent and its argument
     * @return The bytes, as many as there were
     */
    static Phi lambda(final Phi self) {
        return Literal.bytes(
            Bits.shifted(
                Dataized.bytes(self.take("ρ")),
                Expect.integer("the 'b' attribute", self.take("v🌵b"))
            )
        );
    }
}
