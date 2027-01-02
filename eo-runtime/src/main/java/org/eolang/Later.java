/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * An object that may be not calculated yet.
 *
 * <p>The one who asks remembers the answer. A postponed object remembers nothing
 * and is calculated again each time it is asked for.</p>
 *
 * @since 0.78.0
 */
@FunctionalInterface
public interface Later {

    /**
     * Get the object, calculating it if it is not ready.
     *
     * @return The object
     */
    Phi get();
}
