/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What every object does with its voids in the same way.
 *
 * <p>An object keeps its voids in its own fields, so it fills and calculates
 * them itself. The failures are here: what to give to the one who reads an
 * empty void, and how to refuse an argument that has no place. An object without
 * voids refuses every argument the same way.</p>
 *
 * @since 0.78.0
 */
public final class Voids {

    /**
     * Ctor.
     */
    private Voids() {
    }

    /**
     * Refuse to read a void that nobody filled.
     *
     * <p>The void may be a callback that the object gives a reason to, as in
     * {@code cant-read "no such file"}, so the terminator is open.</p>
     *
     * @param name Name of the void
     * @param form Name of the object
     * @return An open terminator
     */
    public static Phi empty(final String name, final String form) {
        return PhTerminator.open("The attribute \"%s\" of %s is not set", name, form);
    }

    /**
     * Refuse an argument given by position.
     *
     * @param pos The position
     * @param form Name of the object
     * @return A sealed terminator
     */
    public static Phi refused(final int pos, final String form) {
        return PhTerminator.sealed(
            "There is no empty void in %s from the position %d on", form, pos
        );
    }

    /**
     * Refuse an argument given by name.
     *
     * @param name Name of the void
     * @param form Name of the object
     * @return A sealed terminator
     */
    public static Phi refused(final String name, final String form) {
        return PhTerminator.sealed(
            "There is no empty void \"%s\" in %s", name.replace("v🌵", ""), form
        );
    }
}
