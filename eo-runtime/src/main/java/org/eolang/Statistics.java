/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * Runtime event counters for one evaluation at a time.
 *
 * @since 0.64.0
 */
public interface Statistics {

    /**
     * Record an EO object allocation.
     */
    void allocated();

    /**
     * Record a dynamic dispatch.
     */
    void dispatched();

    /**
     * Total object allocations recorded so far.
     *
     * @return Number of allocations
     */
    long allocations();

    /**
     * Total dynamic dispatches recorded so far.
     *
     * @return Number of dispatches
     */
    long dispatches();
}
