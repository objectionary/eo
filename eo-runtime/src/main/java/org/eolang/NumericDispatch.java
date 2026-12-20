/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

package org.eolang;

import java.util.function.Supplier;

/**
 * Dispatch on a known numeric literal.
 *
 * <p>The default lives apart from {@link Phi}, whose global package must
 * be initialized without initializing a class that implements it.</p>
 *
 * @since 0.78.0
 */
public interface NumericDispatch {

    /**
     * Take an attribute of a numeric literal of this formation.
     *
     * @param value Known numeric value
     * @param name Attribute name
     * @param origin Ordinary dispatch
     * @return The attribute
     */
    default Phi literal(final double value, final String name, final Supplier<Phi> origin) {
        return origin.get();
    }
}
