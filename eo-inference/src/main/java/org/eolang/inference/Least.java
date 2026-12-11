/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.inference;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.SortedMap;
import java.util.TreeMap;
import java.util.TreeSet;

/**
 * The least object of the row of a void, the one every object its labels
 * name can be seen as (#10151).
 *
 * <p>Each of these objects walks the φ chain of its own through the rows of
 * the φ attributes, itself being the first step of its own chain. The least
 * is the nearest of these objects that every chain reaches. When there is no
 * such object among them, it is the nearest object that all the chains
 * reach, unless two are equally near (#10194). There is no least when two or
 * more objects are named and one of them has a void other than {@code φ},
 * such as the {@code x} of {@code 42 > [x]}, since such an object cannot be
 * seen as what it decorates.</p>
 *
 * @since 0.76.0
 */
final class Least {

    /**
     * The sets of labels, by place, where the rows of the φ attributes are.
     */
    private final Map<String, Map<String, Integer>> table;

    /**
     * The objects that have a void other than {@code φ}.
     */
    private final Set<String> voided;

    /**
     * The labels that name no object.
     */
    private final Set<String> marks;

    /**
     * Ctor.
     *
     * @param told What the walk tells
     * @param marks The labels that name no object
     */
    Least(final Told told, final Set<String> marks) {
        this(told.sets(), Least.owners(told.voids()), marks);
    }

    /**
     * Ctor.
     *
     * @param table The sets of labels, by place
     * @param voided The objects that have a void other than {@code φ}
     * @param marks The labels that name no object
     */
    Least(
        final Map<String, Map<String, Integer>> table, final Set<String> voided,
        final Set<String> marks
    ) {
        this.table = table;
        this.voided = voided;
        this.marks = marks;
    }

    /**
     * The least object of a void, or an empty string when there is none.
     *
     * @param sets The sets of labels of the void, by group
     * @return The locator of the least object, or an empty string
     */
    String of(final Map<String, Integer> sets) {
        final List<String> objects = this.named(sets.keySet());
        final String found;
        if (objects.size() == 1) {
            found = objects.get(0);
        } else if (objects.isEmpty() || objects.stream().anyMatch(this.voided::contains)) {
            found = "";
        } else {
            found = this.nearest(objects);
        }
        return found;
    }

    private String nearest(final List<String> objects) {
        final List<Map<String, Integer>> chains = new ArrayList<>(objects.size());
        for (final String object : objects) {
            chains.add(this.steps(object));
        }
        final List<String> bound = Least.closest(chains, objects);
        final String found;
        if (bound.isEmpty()) {
            final List<String> shared = Least.closest(chains, chains.get(0).keySet());
            if (shared.size() == 1) {
                found = shared.get(0);
            } else {
                found = "";
            }
        } else {
            found = bound.get(0);
        }
        return found;
    }

    private Map<String, Integer> steps(final String start) {
        final Map<String, Integer> dist = new HashMap<>(0);
        final Deque<String> todo = new ArrayDeque<>(1);
        dist.put(start, 0);
        todo.add(start);
        while (!todo.isEmpty()) {
            final String here = todo.poll();
            final Map<String, Integer> row = this.table.getOrDefault(
                String.join(".", here, "φ"), Collections.emptyMap()
            );
            for (final String next : this.named(row.keySet())) {
                if (!dist.containsKey(next)) {
                    dist.put(next, dist.get(here) + 1);
                    todo.add(next);
                }
            }
        }
        return dist;
    }

    private List<String> named(final Set<String> groups) {
        final Set<String> found = new TreeSet<>(new CodeOrder());
        for (final String group : groups) {
            for (final String label : group.split("\t", -1)) {
                if (!label.isEmpty() && !this.marks.contains(label)
                    && label.charAt(0) != '?' && label.charAt(0) != '!') {
                    found.add(label);
                }
            }
        }
        return new ArrayList<>(found);
    }

    private static List<String> closest(
        final List<Map<String, Integer>> chains, final Collection<String> candidates
    ) {
        final SortedMap<Integer, List<String>> rings = new TreeMap<>();
        for (final String candidate : candidates) {
            rings.computeIfAbsent(
                chains.stream()
                    .mapToInt(chain -> chain.getOrDefault(candidate, Integer.MAX_VALUE))
                    .max()
                    .getAsInt(),
                far -> new ArrayList<>(1)
            ).add(candidate);
        }
        return rings.headMap(Integer.MAX_VALUE).values().stream()
            .findFirst()
            .orElse(Collections.emptyList());
    }

    private static Set<String> owners(final Set<String> voids) {
        final Set<String> found = new HashSet<>(0);
        for (final String place : voids) {
            final int dot = place.lastIndexOf('.');
            if (!"φ".equals(place.substring(dot + 1))) {
                found.add(place.substring(0, dot));
            }
        }
        return found;
    }
}
