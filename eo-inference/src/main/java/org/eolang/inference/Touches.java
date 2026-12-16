/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.inference;

import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Pattern;

/**
 * The voids their owners touch, as the code of the owners shows (#10242).
 *
 * <p>An owner touches its void when its own code reads a name off the
 * object in it, calls that object with arguments, hands it to an atom, or
 * hands it to a void of an object known by its name that its own owner
 * touches in turn. Every void of an atom is touched, since inference cannot
 * see into Java, except one that carries a bare type variable, such as
 * {@code ? > value /A?}, since the atom says this way that it hands the
 * object back as it is and never asks it anything (#10243). Handing the
 * object to a void, as in {@code owner.func x}, or to an attribute read off
 * a void, as in {@code a.with x}, touches nothing, since the owner cannot
 * know what that object does with it. Only code inside the owner counts,
 * the formations nested in it among it, but not its tests, which are
 * clients like any other.</p>
 *
 * <p>A place stands for a void when it reads that void off a formation, or
 * reads an attribute that stands for it, the way {@code head} stands for
 * {@code last} in {@code last > head}. What a name is read off is the
 * formation the code names, or else whatever objects the walk tells for
 * that place, so {@code first.head} stands for the {@code last} of a tuple
 * when {@code first} holds tuples. The objects are those of formations, not
 * the values in them, so what one void holds never leaks into another one
 * through a tuple it was stored in.</p>
 *
 * @since 0.76.0
 */
final class Touches {

    /**
     * A step of a locator that only a test passes through.
     */
    private static final Pattern TEST = Pattern.compile("\\.[np]🌵");

    /**
     * The world the walk went over.
     */
    private final World world;

    /**
     * The sets of labels the walk tells, by place.
     */
    private final Map<String, Map<String, Integer>> sets;

    /**
     * The voids each place stands for, once worked out.
     */
    private final Map<String, Set<String>> stands;

    /**
     * The voids of objects known by name each void is handed to.
     */
    private final Map<String, Set<String>> handed;

    /**
     * The voids their owners touch right in their code.
     */
    private final Set<String> direct;

    /**
     * Ctor.
     *
     * @param walked The world the walk went over
     * @param told The sets of labels the walk tells, by place
     */
    Touches(final World walked, final Map<String, Map<String, Integer>> told) {
        this.world = walked;
        this.sets = told;
        this.stands = new HashMap<>(0);
        this.handed = new HashMap<>(0);
        this.direct = new HashSet<>(0);
    }

    /**
     * The voids among these that their owners never touch.
     *
     * @param voids The places of the voids
     * @return The places of those their owners never touch
     */
    Set<String> untouched(final Collection<String> voids) {
        this.find();
        final Set<String> found = new TreeSet<>(new CodeOrder());
        for (final String place : voids) {
            if (!this.touched(place, new HashSet<>(0))) {
                found.add(place);
            }
        }
        return found;
    }

    private boolean touched(final String place, final Set<String> met) {
        boolean result = this.direct.contains(place) || this.opaque(place);
        if (!result && met.add(place)) {
            for (final String next : this.handed.getOrDefault(place, Collections.emptySet())) {
                result = this.touched(next, met);
                if (result) {
                    break;
                }
            }
        }
        return result;
    }

    private boolean opaque(final String place) {
        final String owner = Touches.owner(place);
        return this.world.atom(owner)
            && !this.world.form(owner).generic(place.substring(owner.length() + 1));
    }

    private void find() {
        final Set<String> places = new HashSet<>(this.world.body(""));
        for (final String form : this.world.formations()) {
            places.addAll(this.world.body(form));
        }
        for (final String place : places) {
            if (!Touches.TEST.matcher(place).find()) {
                this.visit(place);
            }
        }
    }

    private void visit(final String place) {
        if (this.world.reads(place) && !"ρ".equals(this.world.read(place).name())) {
            this.touch(place, this.stood(this.world.read(place).of()));
        }
        if (!this.world.args(place).isEmpty()) {
            final Set<String> callee = this.read(place);
            this.touch(place, callee);
            final String form = this.known(place);
            if (callee.isEmpty() && !form.isEmpty()) {
                this.hand(place, form);
            }
        }
    }

    private void hand(final String place, final String form) {
        final Formation shape = this.world.form(form);
        for (final Argument arg : this.world.arguments(place)) {
            final String name = Touches.target(shape, arg);
            for (final String held : this.stood(arg.loc())) {
                if (Touches.inside(place, held)) {
                    if (this.world.atom(form) && !shape.generic(name)) {
                        this.direct.add(held);
                    } else if (shape.open(name)) {
                        this.handed.computeIfAbsent(held, key -> new HashSet<>(1))
                            .add(String.join(".", form, name));
                    }
                }
            }
        }
    }

    private void touch(final String place, final Set<String> held) {
        for (final String one : held) {
            if (Touches.inside(place, one)) {
                this.direct.add(one);
            }
        }
    }

    private Set<String> stood(final String place) {
        final Set<String> found;
        if (this.world.args(place).isEmpty()) {
            found = this.read(place);
        } else {
            found = Collections.emptySet();
        }
        return found;
    }

    private Set<String> read(final String place) {
        if (!this.stands.containsKey(place)) {
            this.stands.put(place, Collections.emptySet());
            final Set<String> found = new HashSet<>(0);
            if (this.world.reads(place) && !"ρ".equals(this.world.read(place).name())) {
                final Read read = this.world.read(place);
                for (final String form : this.forms(read.of())) {
                    found.addAll(this.attribute(form, read.name(), new HashSet<>(0)));
                }
            }
            this.stands.put(place, found);
        }
        return this.stands.get(place);
    }

    private Set<String> attribute(final String form, final String name, final Set<String> met) {
        final Set<String> found = new HashSet<>(0);
        if (this.world.formation(form) && met.add(form)) {
            final Formation shape = this.world.form(form);
            final String place = String.join(".", form, name);
            if (shape.open(name)) {
                found.add(place);
            } else if (shape.has(name) && !this.world.formation(place)) {
                found.addAll(this.stood(place));
            } else if (!shape.has(name) && shape.has("φ") && !shape.open("φ")) {
                found.addAll(this.decorated(form, name, met));
            }
        }
        return found;
    }

    private Set<String> decorated(final String form, final String name, final Set<String> met) {
        final Set<String> found = new HashSet<>(0);
        for (final String inner : this.forms(String.join(".", form, "φ"))) {
            found.addAll(this.attribute(inner, name, met));
        }
        return found;
    }

    private Set<String> forms(final String place) {
        final Set<String> found = new HashSet<>(1);
        final String known = this.known(place);
        if (known.isEmpty()) {
            for (final String group : this.sets.getOrDefault(place, Collections.emptyMap())
                .keySet()) {
                for (final String label : group.split("\t", -1)) {
                    if (this.world.formation(label)) {
                        found.add(label);
                    }
                }
            }
        } else {
            found.add(known);
        }
        return found;
    }

    private String known(final String place) {
        final List<Head> heads = this.world.heads(place);
        final String found;
        if (heads.size() == 1 && "ref".equals(heads.get(0).tag())
            && this.world.formation(heads.get(0).loc())) {
            found = heads.get(0).loc();
        } else {
            found = this.world.copied(place);
        }
        return found;
    }

    private static String target(final Formation shape, final Argument arg) {
        final String name;
        if (arg.name().isEmpty() && arg.slot() < shape.order().size()) {
            name = shape.order().get(arg.slot());
        } else {
            name = arg.name();
        }
        return name;
    }

    private static boolean inside(final String place, final String held) {
        return place.startsWith(String.join("", Touches.owner(held), "."));
    }

    private static String owner(final String held) {
        return held.substring(0, held.lastIndexOf('.'));
    }
}
