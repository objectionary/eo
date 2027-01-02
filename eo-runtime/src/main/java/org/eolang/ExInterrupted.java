/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * Error that stops a computation running on an interrupted thread.
 *
 * <p>A computation never blocks, so a thread that has to be stopped from the
 * outside — a test that outlived its deadline, a program that must shut
 * down — would never notice the interrupt and would keep computing forever,
 * holding a CPU core until the JVM dies. Every endless computation runs atoms
 * or goes from object to object in {@link Normalized}, so these two places look
 * at the thread and throw this error.</p>
 *
 * <p>It is an order to the whole program and not a failure of one object,
 * so neither an atom nor {@code recovered} turns it into a terminator.</p>
 *
 * @since 0.64.0
 */
public final class ExInterrupted extends RuntimeException {

    /**
     * Serialization identifier.
     */
    private static final long serialVersionUID = 597749420437007616L;

    /**
     * Ctor.
     */
    public ExInterrupted() {
        super("The computation was stopped, because its thread was interrupted");
    }
}
