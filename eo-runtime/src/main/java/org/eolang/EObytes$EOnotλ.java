/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "not" of bytes does.
 *
 * <p>This is the only part of the atom that a person writes. Its parent is known
 * from EO, so it is in {@code EObytes$EOnot}.</p>
 *
 * @since 0.78.0
 */
final class EObytes$EOnotλ {

    private EObytes$EOnotλ() {
    }

    /**
     * Turn every bit over.
     *
     * @param self The atom, with its parent
     * @return The bytes, as many as there were
     */
    static Phi lambda(final Phi self) {
        return Literal.bytes(Bits.not(Dataized.bytes(self.take("ρ"))));
    }
}
