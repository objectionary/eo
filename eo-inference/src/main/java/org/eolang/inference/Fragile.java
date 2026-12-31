/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.inference;

import com.github.lombrozo.xnav.Xnav;
import com.yegor256.tojos.Tojos;
import java.util.ArrayList;
import java.util.Collection;

/**
 * The voids of an atom that may hold a terminator.
 *
 * <p>A {@code ?} at the end of the type of a void, as in
 * {@code ? > value /A?} of {@code recovered}, says that the void may hold a
 * terminator and that the atom catches it there. The names of such voids
 * go into the {@code fragile} cell of the row of the atom, and only when
 * there is at least one, so that the walk never takes a termination out of
 * such a void as what the atom gives back (#10281).</p>
 *
 * @since 0.64.0
 */
final class Fragile {

    /**
     * The children of the atom.
     */
    private final Collection<Xnav> kids;

    /**
     * Ctor.
     *
     * @param kids The children of the atom
     */
    Fragile(final Collection<Xnav> kids) {
        this.kids = kids;
    }

    /**
     * Write the names of the fragile voids into the row of the atom.
     *
     * @param rows The rows
     * @param owner The locator of the atom
     */
    void mark(final Tojos rows, final String owner) {
        final Collection<String> found = new ArrayList<>(0);
        for (final Xnav kid : this.kids) {
            final Noted attr = new Noted(kid);
            if ("∅".equals(attr.says("base")) && attr.says("type").endsWith("?")) {
                found.add(attr.says("name"));
            }
        }
        if (!found.isEmpty()) {
            rows.add(owner).set("fragile", String.join(" ", found));
        }
    }
}
