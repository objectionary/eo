/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

package org.eolang;

/**
 * Marker for an atom made by eo-lowering, whose {@code λ} answer is kept.
 *
 * <p>A plain EO object computes its body once, since its {@code φ} sits in
 * {@link AtOnce}. An atom written by hand may have to run every time, as
 * the ones that read a file or a clock do, so {@link PhDefault} asks the
 * atom again on every take. A lowered atom is the body of a plain object
 * in Java clothes: it must answer the same way, computing once per
 * instance and starting empty in a copy. Implementing this marker on the
 * generated class is how {@link PhDefault} tells the two apart.</p>
 *
 * @since 0.78.0
 */
public interface Lowered {
}
