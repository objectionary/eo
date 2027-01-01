/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "times" of a number does.
 *
 * <p>This is the only part of the atom that a person writes. Its voids and its
 * parent are known from EO, so they are in {@code EOnumber$EOtimes}.</p>
 *
 * @since 0.78.0
 */
final class EOnumber$EOtimesλ {

    private EOnumber$EOtimesλ() {
    }

    /**
     * Multiply the number by the argument.
     *
     * @param self The atom, with its parent and its argument
     * @return The product
     */
    static Phi lambda(final Phi self) {
        return Literal.number(
            Dataized.number(self.take("ρ")) * Dataized.number(self.take("v🌵b"))
        );
    }
}
