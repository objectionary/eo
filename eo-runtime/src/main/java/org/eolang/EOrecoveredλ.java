/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "recovered" does.
 *
 * <p>This is the only part of the atom that a person writes. Its voids are
 * known from EO, so they are in {@code EOrecovered}.</p>
 *
 * @since 0.78.0
 */
final class EOrecoveredλ {

    private EOrecoveredλ() {
    }

    /**
     * Give an object that uses the value while it works, and then the alternative.
     *
     * @param self The atom, with its arguments
     * @return The object
     */
    static Phi lambda(final Phi self) {
        return new PhRecovered(self);
    }
}
