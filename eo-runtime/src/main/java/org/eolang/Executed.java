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
 * <p>An interrupted thread has to stop, and {@link ExInterrupted} stops the
 * whole computation, so it leaves every atom it meets. To ask the thread takes
 * as long as a third of an addition, thus only each 64th atom asks.</p>
 *
 * @since 0.78.0
 */
final class Executed {

    /**
     * How many atoms were executed.
     */
    private static int count;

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
        Executed.count += 1;
        if (Executed.count % 64 == 0 && Thread.currentThread().isInterrupted()) {
            throw new ExInterrupted();
        }
        Phi result;
        try {
            result = body.apply(atom);
        } catch (final ExFailure failure) {
            result = PhTerminator.sealed(failure::reason);
        } catch (final ExInterrupted exception) {
            throw exception;
        } catch (final RuntimeException exception) {
            result = PhTerminator.sealed("%s", exception);
        }
        return result;
    }
}
