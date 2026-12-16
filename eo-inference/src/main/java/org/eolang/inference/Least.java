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
 * more objects are named and one of them is a copy that leaves a void other
 * than {@code φ} unbound, such as {@code 42 > [x]} handed over with its
 * {@code x} open, since such a copy is still a function of that void and
 * cannot be seen as what it decorates. A copy that binds every void, as
 * {@code five 3} binds the {@code z} of {@code [z] > five}, is no function
 * any more and can (#10221).</p>
 *
 * <p>A void with two or more objects and no least among them, whose owner
 * never touches it, has the empty formation {@code []} as its least
 * (#10242). Such an owner only returns the object, keeps it, or hands it to
 * a void, so whatever kinds come in, none of them can hurt it, and any
 * object can be seen as {@code []}. A real least always wins.</p>
 *
 * @since 0.76.0
 * @todo #10242:60min Mock a void whose least is {@code []} in lowering.
 *  Now {@code entries.xsl} in {@code eo-lowering} reads the least only when
 *  it is a data object, and gives such a void the kind most copies bind,
 *  as it did before. It should mock the void with an empty formation
 *  instead, and fail loudly if the lowered code ever dataizes that mock,
 *  since that would contradict what inference says.
 */
final class Least {

    /**
     * The sets of labels, by place, where the rows of the φ attributes are.
     */
    private final Map<String, Map<String, Integer>> table;

    /**
     * The labels that name a copy with a void other than {@code φ} left
     * unbound, by place of a void.
     */
    private final Map<String, Set<String>> open;

    /**
     * The labels that name no object.
     */
    private final Set<String> marks;

    /**
     * The places of the voids their owners never touch.
     */
    private final Set<String> idle;

    /**
     * Ctor.
     *
     * @param told What the walk tells
     * @param marks The labels that name no object
     */
    Least(final Told told, final Set<String> marks) {
        this(told.sets(), told.voids(), marks, told.idle());
    }

    /**
     * Ctor.
     *
     * @param table The sets of labels, by place
     * @param open The labels that name a copy with a void left unbound, by
     *  place of a void
     * @param marks The labels that name no object
     * @param idle The places of the voids their owners never touch
     */
    Least(
        final Map<String, Map<String, Integer>> table, final Map<String, Set<String>> open,
        final Set<String> marks, final Set<String> idle
    ) {
        this.table = table;
        this.open = open;
        this.marks = marks;
        this.idle = idle;
    }

    /**
     * The least object of a void, {@code []} when there is none but its
     * owner never touches it, or an empty string.
     *
     * @param place The place of the void
     * @return The locator of the least object, {@code []}, or an empty string
     */
    String of(final String place) {
        final List<String> objects = this.named(
            this.table.getOrDefault(place, Collections.emptyMap()).keySet()
        );
        final Set<String> functions = this.open.getOrDefault(place, Collections.emptySet());
        String found = "";
        if (objects.size() == 1) {
            found = objects.get(0);
        } else if (!objects.isEmpty() && objects.stream().noneMatch(functions::contains)) {
            found = this.nearest(objects);
        }
        if (found.isEmpty() && objects.size() > 1 && this.idle.contains(place)) {
            found = "[]";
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
}
