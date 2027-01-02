/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "name" of "os" does.
 *
 * <p>This is the only part of the atom that a person writes. The rest is known from
 * EO, so it is in {@code EOos$EOname}.</p>
 *
 * @since 0.78.0
 */
final class EOos$EOnameλ {

    /**
     * The name, which stays the same while the program runs.
     */
    private static final Phi NAME = Literal.text(System.getProperty("os.name"));

    private EOos$EOnameλ() {
    }

    /**
     * Give the name of the operating system.
     *
     * @param self The atom
     * @return The name, as Java knows it
     */
    static Phi lambda(final Phi self) {
        return EOos$EOnameλ.NAME;
    }
}
