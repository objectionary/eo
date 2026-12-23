/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Iterator;
import java.util.Map;

/**
 * The calculations of helpers that the atom of one entry may call.
 *
 * <p>A helper is an object inside another object, and its atom may keep its
 * calculation in a static method. The atom of the object right around the
 * helper may call that method. When the helper has no name in EO, its last
 * name starts with {@code a🌵}, and the object right around it may have no
 * atom at all. That is why such a helper is offered to every entry that is
 * inside the same named object, and to the entry of that object. For
 * example, {@code Φ.number.sine.a🌵16-4.a🌵17-6} is offered to
 * {@code Φ.number.sine}, but not to {@code Φ.number.cosine}. The offers come
 * in the order of the entries.</p>
 *
 * <p>Two helpers may do the same work. If each of them could call the other,
 * their methods would call one another forever. That is why an entry that
 * has a calculation of its own only gets the helpers that are nested deeper
 * than it is, and those that are nested as deep as it is but come before it.
 * This way no chain of calls comes back to where it started.</p>
 *
 * @since 0.64.0
 */
final class Offers implements Iterable<String> {

    /**
     * The locator of the entry whose atom may call the helpers.
     */
    private final String user;

    /**
     * The lines of the entries that have atoms, in their order.
     */
    private final Collection<String> lines;

    /**
     * The calculations each entry has, by the locator of the entry.
     */
    private final Map<String, Collection<String>> closures;

    /**
     * Ctor.
     *
     * @param locator The locator of the entry whose atom may call the helpers
     * @param entries The lines of the entries that have atoms, in their order
     * @param made The calculations each entry has, by the locator of the entry
     */
    Offers(
        final String locator, final Collection<String> entries,
        final Map<String, Collection<String>> made
    ) {
        this.user = locator;
        this.lines = entries;
        this.closures = made;
    }

    @Override
    public Iterator<String> iterator() {
        final Collection<String> offers = new ArrayList<>(0);
        boolean passed = false;
        for (final String line : this.lines) {
            final String helper = line.stripTrailing().split("\t", -1)[1];
            passed = passed || this.user.equals(helper);
            if (this.visible(helper) && this.below(helper, passed)) {
                offers.addAll(this.closures.get(helper));
            }
        }
        return offers.iterator();
    }

    private boolean visible(final String helper) {
        final String parent = helper.substring(0, helper.lastIndexOf('.'));
        return this.user.equals(parent)
            || helper.startsWith("a🌵", parent.length() + 1)
            && String.format("%s.", this.user).startsWith(
                String.format("%s.", parent.replaceFirst("(\\.a🌵[^.]+)+$", ""))
            );
    }

    private boolean below(final String helper, final boolean passed) {
        final int gap = helper.split("\\.").length - this.user.split("\\.").length;
        return this.closures.get(this.user).isEmpty() || gap > 0 || gap == 0 && !passed;
    }
}
