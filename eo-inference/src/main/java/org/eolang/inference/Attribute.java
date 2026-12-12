/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.inference;

/**
 * One attribute of a formation, as {@code facts.xml} states it.
 *
 * <p>An attribute is a void or not, and a void may declare the formation
 * it holds ({@code ? > code /Q.number}), which it then answers in every
 * copy, next to what calls put into it (design doc 4.3, declared
 * types).</p>
 *
 * <p>A member of a package that says {@code +internal} is kept to its
 * package, the way an attribute written with {@code >>} is kept to its file,
 * so it counts as hidden, though its name is the one its file gives it
 * (#10172).</p>
 *
 * @param open Whether it is a void
 * @param holds The formation it is declared to hold, empty when none
 * @param variable The type variable it carries, empty when none
 * @param internal Whether it is a member its package keeps to itself
 * @since 0.76.0
 */
record Attribute(boolean open, String holds, String variable, boolean internal) {
}
