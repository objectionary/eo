/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collection;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * The entries of a build in the order {@link Rendering} renders them.
 *
 * <p>The entries of the objects with stubs come first, and every one of
 * them comes after the entries of the stubs its protocol fires. The
 * rendering of an entry may hand the next entries the Java of its stub, and
 * an entry that fires that stub computes it by that Java, with no object
 * built. So {@code Φ.number.floor}, whose protocol fires the stub of
 * {@code Φ.number.minus}, comes after {@code Φ.number.minus}, even though
 * the planting put it first. Stubs that fire one another all come, the one
 * the walk reaches last first. All the other entries follow, in the order
 * of the entries.</p>
 *
 * @since 0.64.0
 */
final class Ordered implements Iterable<String> {

    /**
     * How the protocol says a λ fired.
     */
    private static final Pattern FIRED = Pattern.compile("λ=\"([^\"]+)\"");

    /**
     * The table {@code stubs.tsv}, which may be absent.
     */
    private final Path stubs;

    /**
     * The directory with the protocols.
     */
    private final Path protocols;

    /**
     * The lines of {@code entries.tsv}, in their order.
     */
    private final Collection<String> lines;

    /**
     * Ctor.
     *
     * @param table The table {@code stubs.tsv}, which may be absent
     * @param dir The directory with the protocols
     * @param entries The lines of {@code entries.tsv}, in their order
     */
    Ordered(final Path table, final Path dir, final Collection<String> entries) {
        this.stubs = table;
        this.protocols = dir;
        this.lines = entries;
    }

    @Override
    public Iterator<String> iterator() {
        final Map<String, String> lambdas = new HashMap<>(0);
        try {
            if (Files.exists(this.stubs)) {
                for (final String stub : Files.readAllLines(this.stubs, StandardCharsets.UTF_8)) {
                    final String[] cells = stub.split("\t", -1);
                    if (cells.length > 1) {
                        lambdas.put(cells[1], cells[0]);
                    }
                }
            }
            final Map<String, String> stubbed = new LinkedHashMap<>(0);
            for (final String line : this.lines) {
                final String lambda = lambdas.get(line.split("\t", -1)[1]);
                if (lambda != null) {
                    stubbed.put(lambda, line);
                }
            }
            final Set<String> sorted = new LinkedHashSet<>(0);
            final Set<String> seen = new HashSet<>(0);
            for (final String lambda : stubbed.keySet()) {
                this.visit(lambda, stubbed, seen, sorted);
            }
            sorted.addAll(this.lines);
            return sorted.iterator();
        } catch (final IOException ex) {
            throw new UncheckedIOException(
                String.format("Cannot order the entries by the stubs in %s", this.stubs), ex
            );
        }
    }

    private void visit(
        final String lambda, final Map<String, String> stubbed, final Set<String> seen,
        final Set<String> sorted
    ) throws IOException {
        if (seen.add(lambda)) {
            for (final String fired : this.fired(stubbed.get(lambda))) {
                if (stubbed.containsKey(fired)) {
                    this.visit(fired, stubbed, seen, sorted);
                }
            }
            sorted.add(stubbed.get(lambda));
        }
    }

    private Collection<String> fired(final String line) throws IOException {
        final Path protocol = this.protocols.resolve(
            new Locator(line.split("\t", -1)[1]).protocol()
        );
        final Collection<String> lambdas = new ArrayList<>(0);
        if (Files.exists(protocol)) {
            final Matcher fired = Ordered.FIRED.matcher(
                Files.readString(protocol, StandardCharsets.UTF_8)
            );
            while (fired.find()) {
                lambdas.add(fired.group(1));
            }
        }
        return lambdas;
    }
}
