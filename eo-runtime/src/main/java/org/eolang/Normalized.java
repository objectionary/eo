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
 * <p>An endless loop stops with {@link ExInterrupted} when its thread is
 * interrupted. To ask the thread takes time and most loops have only a few
 * steps, thus only each 64th step asks.</p>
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
        int steps = 0;
        while (!(current instanceof PhData || current instanceof PhTerminator)) {
            steps += 1;
            if (steps % 64 == 0 && Thread.currentThread().isInterrupted()) {
                throw new ExInterrupted();
            }
            if (current instanceof Atom atom) {
                current = atom.lambda();
            } else {
                current = current.take("φ");
            }
        }
        return current;
    }
}
