/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "gt" of a number does.
 *
 * <p>This is the only part of the atom that a person writes. Its voids and its
 * parent are known from EO, so they are in {@code EOnumber$EOgt}.</p>
 *
 * @since 0.78.0
 */
final class EOnumber$EOgtλ {

    private EOnumber$EOgtλ() {
    }

    /**
     * Compare the number with the argument.
     *
     * @param self The atom, with its parent and its argument
     * @return True if the number is greater, false otherwise
     */
    static Phi lambda(final Phi self) {
        return Literal.bool(
            Expect.number("the 'ρ' attribute", self.take("ρ"))
                > Expect.number("the 'b' attribute", self.take("v🌵b"))
        );
    }
}
