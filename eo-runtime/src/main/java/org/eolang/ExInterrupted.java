/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * Error that stops a computation running on an interrupted thread.
 *
 * <p>Dataization is a long chain of attribute lookups, where nothing ever
 * blocks. A thread that has to be stopped from the outside — a test that
 * outlived its deadline, a program that must shut down — therefore never
 * notices the interrupt and keeps computing forever, holding a CPU core
 * until the JVM dies. This error stops it.</p>
 *
 * @since 0.64.0
 * @todo #10560:60min Throw this error. The old runtime did it in every lookup of
 *  an attribute, and the new one must not, because it has to be fast. The
 *  places are Executed, before an atom runs, and the loop of Normalized.
 *  Executed has to let it through, otherwise it becomes a terminator and
 *  "recovered" hides it. Until then a test that never ends is reported as
 *  skipped after "eo.deadline", but its thread goes on, next to the tests
 *  that come after it.
 */
public final class ExInterrupted extends ExAbstract {

    /**
     * Serialization identifier.
     */
    private static final long serialVersionUID = 597749420437007616L;

    /**
     * Ctor.
     *
     * @param cause Exception cause
     */
    public ExInterrupted(final String cause) {
        super(cause);
    }
}
