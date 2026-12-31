/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

/**
 * Which optional diagnostic artifacts the transpiler emits: transformation
 * steps (intermediate XMIR dumps), source locations (PhSafe wrappers), and
 * the XMIR of every object in the Javadoc of its class.
 *
 * @since 0.73.1
 */
final class Tracking {

    /**
     * Whether to track transformation steps into intermediate XMIR files.
     */
    private final boolean steps;

    /**
     * Whether to wrap dispatched objects with location info.
     */
    private final boolean locations;

    /**
     * Whether to put the XMIR of every object into the Javadoc of its class.
     */
    private final boolean xmir;

    /**
     * Ctor, without the XMIR in the Javadoc.
     *
     * @param steps Whether to track transformation steps
     * @param locations Whether to wrap dispatched objects with location info
     */
    Tracking(final boolean steps, final boolean locations) {
        this(steps, locations, false);
    }

    /**
     * Ctor.
     *
     * @param steps Whether to track transformation steps
     * @param locations Whether to wrap dispatched objects with location info
     * @param xmir Whether to put the XMIR of every object into the Javadoc of its class
     */
    Tracking(final boolean steps, final boolean locations, final boolean xmir) {
        this.steps = steps;
        this.locations = locations;
        this.xmir = xmir;
    }

    /**
     * Whether to track transformation steps into intermediate XMIR files.
     *
     * @return True if steps are tracked
     */
    boolean steps() {
        return this.steps;
    }

    /**
     * Whether to wrap dispatched objects with location info.
     *
     * @return True if locations are tracked
     */
    boolean locations() {
        return this.locations;
    }

    /**
     * Whether to put the XMIR of every object into the Javadoc of its class.
     *
     * @return True if the XMIR goes into the Javadoc
     */
    boolean xmir() {
        return this.xmir;
    }
}
