/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.Arrays;

/**
 * What the atom "eq" of bytes does.
 *
 * <p>This is the only part of the atom that a person writes. Its voids and its
 * parent are known from EO, so they are in {@code EObytes$EOeq}.</p>
 *
 * @since 0.78.0
 */
final class EObytes$EOeqλ {

    private EObytes$EOeqλ() {
    }

    /**
     * Compare the bytes with the ones of the argument.
     *
     * @param self The atom, with its parent and its argument
     * @return True if they are the same, false otherwise
     */
    static Phi lambda(final Phi self) {
        return Literal.bool(
            Arrays.equals(
                Dataized.bytes(self.take("v🌵b").take("as-bytes")),
                Dataized.bytes(self.take("ρ"))
            )
        );
    }
}
