/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.function.UnaryOperator;

/**
 * Execution of an atom, the way from its body written in Java to an EO object.
 *
 * <p>EO has no exceptions. The body may throw one, usually because its argument
 * is a terminated computation, but it never leaves the atom: the result is a
 * terminator then, with the message of the exception as its reason. Nobody reads
 * the message here, it waits until the terminator fails.</p>
 *
 * @since 0.78.0
 */
final class Executed {

    /**
     * Ctor.
     */
    private Executed() {
    }

    /**
     * Execute the atom.
     *
     * @param atom The atom, with its arguments
     * @param body What it does
     * @return The result, or a terminator if the body failed
     */
    static Phi phi(final Phi atom, final UnaryOperator<Phi> body) {
        Phi result;
        try {
            result = body.apply(atom);
        } catch (final ExFailure failure) {
            result = PhTerminator.sealed(failure::reason);
        } catch (final RuntimeException exception) {
            result = PhTerminator.sealed("%s", exception);
        }
        return result;
    }
}
