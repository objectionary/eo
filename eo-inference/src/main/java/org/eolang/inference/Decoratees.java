/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.inference;

import java.io.IOException;
import java.io.InputStream;
import java.io.Writer;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Pattern;
import javax.xml.stream.XMLInputFactory;
import javax.xml.stream.XMLStreamConstants;
import javax.xml.stream.XMLStreamException;
import javax.xml.stream.XMLStreamReader;

/**
 * The objects inference makes up for kinds that share no object, written
 * down as {@code decoratees.xml} (#10228).
 *
 * <p>A void that copies bind to objects of more than one kind, with no
 * least object they all can be seen as, tells a later goal nothing about
 * what it holds. When none of those kinds decorates anything and none is an
 * atom, nothing stops them from decorating one more object made for them
 * alone, and that object then is their least. So every such void gives its
 * kinds to one group, and two groups that share a kind are one group, since
 * a kind can decorate only one object. Each group gets a new top-level
 * object, {@code Φ.a🌵inf-1}, {@code Φ.a🌵inf-2} and so on, numbered in the
 * order of the first kind of each group, so the same program always gets the
 * same names. The object holds every name all the kinds of its group have,
 * besides voids, tests and the names the compiler made, and only those: a
 * kind finds each of them in itself before it looks into what it decorates,
 * so neither the lookup of a name nor dataization changes.</p>
 *
 * <p>A void is left alone when any of its kinds already decorates an object
 * or is an atom, when any of them belongs to an object the program did not
 * write, such as one pulled from a dependency, and when all of them are
 * local formations, written in a test, an argument or an auto-named object,
 * which {@code vet} does not warn of anyway. The empty formation
 * {@code []}, the least of a void its owner never touches, is no least
 * here, since a made-up object is a real least and wins over it (#10242).
 * The facts and the answers are read as streams, since in eo-runtime they
 * weigh tens of megabytes.</p>
 *
 * @since 0.64.0
 */
public final class Decoratees {

    /**
     * A step of a locator that only a local formation passes through.
     */
    private static final Pattern LOCAL = Pattern.compile("\\.(a🌵|p🌵|n🌵|α\\d)");

    /**
     * The names a made-up object never holds: the decoratee, the atom, and
     * the names the compiler made.
     */
    private static final Pattern HIDDEN = Pattern.compile("^(φ|λ|a🌵.*|p🌵.*|n🌵.*)$");

    /**
     * The end of a line in the table.
     */
    private static final String EOL = String.valueOf('\n');

    /**
     * The directory with {@code facts.xml} and {@code answers.xml}.
     */
    private final Path tables;

    /**
     * The locators of the top-level objects the program wrote itself.
     */
    private final Collection<String> owned;

    /**
     * Ctor.
     *
     * @param dir The directory with {@code facts.xml} and {@code answers.xml}
     * @param own The locators of the top-level objects the program wrote
     */
    public Decoratees(final Path dir, final Collection<String> own) {
        this.tables = dir;
        this.owned = own;
    }

    /**
     * Write the groups and their objects into a file.
     *
     * @param file The file to write
     * @return How many objects were made up
     * @throws IOException If a table cannot be read or the file written
     */
    public int write(final Path file) throws IOException {
        final Map<String, Set<String>> names = new HashMap<>(0);
        final Set<String> voids = new HashSet<>(0);
        Decoratees.facts(this.tables.resolve("facts.xml"), names, voids);
        final List<Set<String>> groups = Decoratees.united(
            this.kinds(this.tables.resolve("answers.xml"), names, voids)
        );
        Files.createDirectories(file.toAbsolutePath().getParent());
        try (Writer out = Files.newBufferedWriter(file, StandardCharsets.UTF_8)) {
            out.append("<?xml version=\"1.0\" encoding=\"UTF-8\"?>").append(Decoratees.EOL)
                .append("<decoratees>").append(Decoratees.EOL);
            for (int idx = 0; idx < groups.size(); ++idx) {
                out.append("  <o loc=\"Φ.a🌵inf-").append(String.valueOf(idx + 1))
                    .append("\">").append(Decoratees.EOL);
                for (final String kind : groups.get(idx)) {
                    out.append("    <kind loc=\"").append(Decoratees.quoted(kind))
                        .append("\"/>").append(Decoratees.EOL);
                }
                for (final String name : Decoratees.shared(groups.get(idx), names)) {
                    out.append("    <attr name=\"").append(Decoratees.quoted(name))
                        .append("\"/>").append(Decoratees.EOL);
                }
                out.append("  </o>").append(Decoratees.EOL);
            }
            out.append("</decoratees>").append(Decoratees.EOL);
        }
        return groups.size();
    }

    private List<Set<String>> kinds(
        final Path answers, final Map<String, Set<String>> names, final Set<String> voids
    ) throws IOException {
        try (InputStream input = Files.newInputStream(answers)) {
            return this.rows(Decoratees.reader(input), names, voids);
        } catch (final XMLStreamException ex) {
            throw new IOException(String.format("Cannot read the answers in %s", answers), ex);
        }
    }

    private List<Set<String>> rows(
        final XMLStreamReader xml, final Map<String, Set<String>> names, final Set<String> voids
    ) throws XMLStreamException {
        final List<Set<String>> found = new ArrayList<>(0);
        final Deque<String> path = new ArrayDeque<>(0);
        String loc = "";
        Set<String> kinds = new TreeSet<>(new CodeOrder());
        while (xml.hasNext()) {
            final int event = xml.next();
            if (event == XMLStreamConstants.START_ELEMENT) {
                if ("o".equals(xml.getLocalName())) {
                    loc = xml.getAttributeValue(null, "loc");
                    kinds = new TreeSet<>(new CodeOrder());
                } else if (Decoratees.real(xml)) {
                    kinds.clear();
                } else if ("is".equals(xml.getLocalName()) && !path.contains("reduced")) {
                    kinds.add(xml.getAttributeValue(null, "loc"));
                }
                path.push(xml.getLocalName());
            } else if (event == XMLStreamConstants.END_ELEMENT) {
                path.pop();
                if ("o".equals(xml.getLocalName())
                    && this.lonely(voids.contains(loc), kinds, names)) {
                    found.add(kinds);
                }
            }
        }
        return found;
    }

    private boolean lonely(
        final boolean open, final Set<String> kinds, final Map<String, Set<String>> names
    ) {
        return open && kinds.size() > 1
            && !kinds.stream().allMatch(kind -> Decoratees.LOCAL.matcher(kind).find())
            && kinds.stream().allMatch(kind -> names.containsKey(kind) && this.own(kind));
    }

    private boolean own(final String kind) {
        return this.owned.stream().anyMatch(
            top -> kind.equals(top) || kind.startsWith(String.join("", top, "."))
        );
    }

    private static List<Set<String>> united(final List<Set<String>> found) {
        final List<Set<String>> groups = new ArrayList<>(0);
        for (final Set<String> kinds : found) {
            final Set<String> group = new TreeSet<>(new CodeOrder());
            group.addAll(kinds);
            final List<Set<String>> touched = new ArrayList<>(0);
            for (final Set<String> other : groups) {
                if (other.stream().anyMatch(group::contains)) {
                    touched.add(other);
                    group.addAll(other);
                }
            }
            groups.removeAll(touched);
            groups.add(group);
        }
        final CodeOrder order = new CodeOrder();
        groups.sort(
            (left, right) -> order.compare(left.iterator().next(), right.iterator().next())
        );
        return groups;
    }

    private static Set<String> shared(
        final Set<String> group, final Map<String, Set<String>> names
    ) {
        final Set<String> common = new TreeSet<>(names.get(group.iterator().next()));
        for (final String kind : group) {
            common.retainAll(names.get(kind));
        }
        return common;
    }

    private static void facts(
        final Path facts, final Map<String, Set<String>> names, final Set<String> voids
    ) throws IOException {
        try (InputStream input = Files.newInputStream(facts)) {
            final XMLStreamReader xml = Decoratees.reader(input);
            String type = "";
            boolean complete = false;
            while (xml.hasNext()) {
                final boolean start = xml.next() == XMLStreamConstants.START_ELEMENT;
                if (start && "type".equals(xml.getLocalName())) {
                    type = xml.getAttributeValue(null, "id");
                    complete = Decoratees.typed(xml, names);
                } else if (start && "attr".equals(xml.getLocalName())) {
                    Decoratees.attr(xml, complete, names.get(type), voids);
                }
            }
        } catch (final XMLStreamException ex) {
            throw new IOException(String.format("Cannot read the facts in %s", facts), ex);
        }
    }

    private static boolean typed(
        final XMLStreamReader xml, final Map<String, Set<String>> names
    ) {
        final boolean complete = "true".equals(xml.getAttributeValue(null, "complete"));
        if (complete) {
            names.put(xml.getAttributeValue(null, "id"), new TreeSet<>());
        }
        return complete;
    }

    private static void attr(
        final XMLStreamReader xml, final boolean complete, final Set<String> names,
        final Set<String> voids
    ) {
        final String name = xml.getAttributeValue(null, "name");
        final boolean empty = "true".equals(xml.getAttributeValue(null, "void"));
        if (empty && !"ρ".equals(name)) {
            voids.add(xml.getAttributeValue(null, "type"));
        } else if (!empty && complete && !Decoratees.HIDDEN.matcher(name).matches()) {
            names.add(name);
        }
    }

    private static boolean real(final XMLStreamReader xml) {
        return "least".equals(xml.getLocalName())
            && !"[]".equals(xml.getAttributeValue(null, "loc"));
    }

    private static String quoted(final String text) {
        return text.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
            .replace("\"", "&quot;");
    }

    private static XMLStreamReader reader(final InputStream input) throws XMLStreamException {
        final XMLInputFactory factory = XMLInputFactory.newInstance();
        factory.setProperty(XMLInputFactory.SUPPORT_DTD, false);
        return factory.createXMLStreamReader(input, "UTF-8");
    }
}
