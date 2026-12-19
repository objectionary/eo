/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.concurrent.atomic.AtomicLong;

/**
 * Thread-safe runtime event counters.
 *
 * @since 0.64.0
 */
final class StCounting implements Statistics {

    /**
     * EO objects allocated.
     */
    private final AtomicLong objects = new AtomicLong();

    /**
     * Dynamic dispatch calls.
     */
    private final AtomicLong calls = new AtomicLong();

    @Override
    public void allocated() {
        this.objects.incrementAndGet();
    }

    @Override
    public void dispatched() {
        this.calls.incrementAndGet();
    }

    @Override
    public long allocations() {
        return this.objects.get();
    }

    @Override
    public long dispatches() {
        return this.calls.get();
    }
}
