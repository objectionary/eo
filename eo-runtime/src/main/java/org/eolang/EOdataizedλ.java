/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "dataized" does.
 *
 * <p>This is the only part of the atom that a person writes. Its void is
 * known from EO, so it is in {@code EOdataized}.</p>
 *
 * @since 0.78.0
 */
final class EOdataizedλ {

    private EOdataizedλ() {
    }

    /**
     * Dataize the target.
     *
     * @param self The atom, with its argument
     * @return The bytes of the target
     */
    static Phi lambda(final Phi self) {
        return Literal.bytes(Dataized.bytes(self.take("v🌵target")));
    }
}
