/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * The way to an attribute that an object doesn't declare itself.
 *
 * <p>A regular object looks for it in the one it decorates, and an atom looks
 * for it in the result of its λ. If it's not there either, the terminator names
 * the object that was asked first, because the program mentions that one and
 * may know nothing about the rest.</p>
 *
 * <p>The parent is never looked for this way. An object either declares it or
 * not, and answers at once. The decorated object may have a parent, but it is
 * the parent of that object only.</p>
 *
 * @since 0.78.0
 */
public final class Decorated {

    /**
     * Ctor.
     */
    private Decorated() {
    }

    /**
     * Take the attribute of the decorated object.
     *
     * @param host The object that was asked for the attribute
     * @param form Name of that object
     * @param phi The object it decorates, or the result of its λ
     * @param name Name of the attribute
     * @return The attribute, or a terminator if nobody has it
     */
    public static Phi take(
        final Phi host, final String form, final Phi phi, final String name
    ) {
        final Phi found = phi.take(name);
        final Phi result;
        if (found instanceof PhTerminator terminator && terminator.lacks(phi, name)) {
            result = PhTerminator.absent(host, form, name);
        } else {
            result = found;
        }
        return result;
    }
}
