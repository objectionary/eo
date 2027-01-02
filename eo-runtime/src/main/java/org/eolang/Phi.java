/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * An EO object.
 *
 * <p>An argument is always {@link Later}. An object is ready to be an argument,
 * so it gives itself. An argument that is not calculated yet is a method of
 * the object that passes it, like {@code this::arg0}. It is called when the
 * argument is needed for the first time.</p>
 *
 * <p>An application makes a new object and leaves the old one as it was. The
 * new object gets the filled voids of the old one and calculates its other
 * attributes again.</p>
 *
 * <p>A name with a cactus can't be written in EO, so nobody outside can read
 * such an attribute. These are the voids, like {@code v🌵x}. Only the voids "φ"
 * and "ρ" keep their names.</p>
 *
 * @since 0.1
 */
public interface Phi extends Later {

    /**
     * The root object {@code Q}, where the top-level objects of the program are
     * taken from.
     */
    Phi Φ = Phi.root();

    /**
     * Take an attribute, calculating it if that has not happened yet.
     *
     * @param name Name of the attribute
     * @return The attribute, or a terminator if nobody declares it
     */
    Phi take(String name);

    /**
     * Fill the first empty void, starting from the given position.
     *
     * <p>If there is no such void, the result is a terminator, so a wrong
     * application stops the program only when its result is needed.</p>
     *
     * @param pos Position to start from
     * @param obj The argument
     * @return New object, or a terminator
     */
    Phi with(int pos, Later obj);

    /**
     * Fill the void with the given name.
     *
     * @param name Name of the void
     * @param obj The argument
     * @return New object, or a terminator if there is no such void or it is filled
     */
    Phi with(String name, Later obj);

    /**
     * Make the root object.
     *
     * <p>Its class is generated together with the program, and this one has to
     * compile without it, so it is found by its name.</p>
     *
     * @return The object
     */
    private static Phi root() {
        try {
            return (Phi) Class.forName("org.eolang.Q").getDeclaredConstructor().newInstance();
        } catch (final ReflectiveOperationException ex) {
            throw new IllegalStateException(
                "There is no class org.eolang.Q, which eo-maven-plugin makes in its goal \"transpile\"",
                ex
            );
        }
    }
}
