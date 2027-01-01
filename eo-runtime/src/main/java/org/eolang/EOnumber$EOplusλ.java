/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "plus" of a number does.
 *
 * <p>This is the only part of the atom that a person writes. Its voids and its
 * parent are known from EO, so they are in {@code EOnumber$EOplus}.</p>
 *
 * @since 0.78.0
 */
final class EOnumber$EOplusλ {

    private EOnumber$EOplusλ() {
    }

    /**
     * Add the argument to the number.
     *
     * @param self The atom, with its parent and its argument
     * @return The sum
     */
    static Phi lambda(final Phi self) {
        return Literal.number(
            Dataized.number(self.take("ρ")) + Dataized.number(self.take("v🌵b"))
        );
    }
}
