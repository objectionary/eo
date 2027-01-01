/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * Normalization, the way from an object to what its computation ends with.
 *
 * <p>It is a loop that goes from object to object until it meets raw bytes or a
 * terminator. An {@link Atom} leads to the result of its λ, a regular object
 * leads to the one it decorates. The Java stack stays the same however many
 * objects decorate each other.</p>
 *
 * @since 0.78.0
 */
public final class Normalized {

    /**
     * Ctor.
     */
    private Normalized() {
    }

    /**
     * Normalize the object.
     *
     * @param phi The object
     * @return Raw bytes, or the terminator the computation ends with
     */
    public static Phi phi(final Phi phi) {
        Phi current = phi;
        while (!(current instanceof PhData || current instanceof PhTerminator)) {
            if (current instanceof Atom atom) {
                current = atom.lambda();
            } else {
                current = current.take("φ");
            }
        }
        return current;
    }
}
