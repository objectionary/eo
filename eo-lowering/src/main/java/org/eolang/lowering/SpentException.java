/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import java.io.IOException;

/**
 * The error that says a run of phino was stopped because it fired too many
 * atoms.
 *
 * <p>A run of phino may be given a limit of firings. When it reaches this
 * limit, phino stops by itself, writes a {@code spent} element into its
 * protocol, and exits normally. Then this error is thrown. The number of
 * firings does not depend on how busy the computer is, so the same run is
 * stopped at the same place in every build.</p>
 *
 * <p>This error is an {@link IOException} for the same reasons as
 * {@link KilledException} is: the cache lets it pass through, and stores
 * nothing for the run that was stopped.</p>
 *
 * @since 0.69.0
 */
final class SpentException extends IOException {

    /**
     * Serialization marker.
     */
    private static final long serialVersionUID = 0x5370656E74L;

    /**
     * Ctor.
     *
     * @param message Which run was stopped, and after how many firings
     */
    SpentException(final String message) {
        super(message);
    }
}
