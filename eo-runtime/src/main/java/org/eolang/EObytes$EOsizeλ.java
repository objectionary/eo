/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "size" of bytes does.
 *
 * <p>This is the only part of the atom that a person writes. Its parent is known
 * from EO, so it is in {@code EObytes$EOsize}.</p>
 *
 * @since 0.78.0
 */
final class EObytes$EOsizeλ {

    private EObytes$EOsizeλ() {
    }

    /**
     * Count the bytes.
     *
     * @param self The atom, with its parent
     * @return How many of them there are
     */
    static Phi lambda(final Phi self) {
        return Literal.number(Dataized.bytes(self.take("ρ")).length);
    }
}
