/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Deque;
import java.util.HashSet;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Pattern;
import javax.xml.stream.XMLInputFactory;
import javax.xml.stream.XMLStreamConstants;
import javax.xml.stream.XMLStreamException;
import javax.xml.stream.XMLStreamReader;

/**
 * The voids of a program that its copies bind to objects of more than
 * one kind.
 *
 * <p>{@link MjVet} warns of every such void, and says why.</p>
 *
 * <p>The voids are read off {@code facts.xml}, all but {@code ρ}, and the
 * objects bound to each of them off its row in {@code answers.xml}: every
 * object any set of labels names. A terminator, an unknown and data name
 * no object, and the objects the copies reduce to are left aside, since
 * they say what the void becomes, not what it is bound to. A void whose
 * least object is {@code bytes}, {@code string} or {@code number} is left
 * aside too: every object bound to it decorates that data object, so the
 * void can always be seen as that data (#10151). So is a callback, a void
 * bound only to local formations: those written in a test, in an argument,
 * or inside an auto-named object, which no other object can reach by its
 * name. Every such formation is a kind of its own, so a void that two
 * places hand a formation would be named forever. Both files are read as
 * streams, since in eo-runtime they weigh tens of megabytes.</p>
 *
 * @since 0.64.0
 * @todo #10169:45min Make {@code lower} plant the least object of a void
 *  before the carrier that most of its copies bind. {@code eo:holds} in
 *  {@code entries.xsl} of eo-lowering falls back to {@code eo:most}, so a
 *  void bound to {@code bytes} and {@code string} may be planted as a
 *  string, which is wrong for the callers that give it bytes, while this
 *  class no longer warns of such a void.
 */
final class Mixed {

    /**
     * A step of a locator that only a local formation passes through: a
     * test, an argument, or an auto-named object.
     */
    private static final Pattern LOCAL = Pattern.compile("\\.(a🌵|p🌵|n🌵|α\\d)");

    /**
     * The directory with {@code facts.xml} and {@code answers.xml}.
     */
    private final Path tables;

    /**
     * Ctor.
     *
     * @param dir The directory with {@code facts.xml} and {@code answers.xml}
     */
    Mixed(final Path dir) {
        this.tables = dir;
    }

    /**
     * One line for every such void, in the order of the answers, which says
     * what objects it is bound to.
     *
     * @return The lines, for the log
     * @throws IOException If a table cannot be read
     */
    Collection<String> lines() throws IOException {
        try (InputStream input = Files.newInputStream(this.tables.resolve("answers.xml"))) {
            return Mixed.mixed(
                Mixed.reader(input), Mixed.voids(this.tables.resolve("facts.xml"))
            );
        } catch (final XMLStreamException ex) {
            throw new IOException(
                String.format("Cannot read the answers in %s", this.tables), ex
            );
        }
    }

    private static Collection<String> mixed(final XMLStreamReader xml, final Set<String> voids)
        throws XMLStreamException {
        final Collection<String> lines = new ArrayList<>(0);
        final Deque<String> path = new ArrayDeque<>(0);
        String loc = "";
        String least = "";
        final Set<String> kinds = new TreeSet<>();
        while (xml.hasNext()) {
            final int event = xml.next();
            if (event == XMLStreamConstants.START_ELEMENT) {
                if ("o".equals(xml.getLocalName())) {
                    loc = xml.getAttributeValue(null, "loc");
                    least = "";
                    kinds.clear();
                } else if ("least".equals(xml.getLocalName())) {
                    least = xml.getAttributeValue(null, "loc");
                } else if ("is".equals(xml.getLocalName()) && !path.contains("reduced")) {
                    kinds.add(xml.getAttributeValue(null, "loc"));
                }
                path.push(xml.getLocalName());
            } else if (event == XMLStreamConstants.END_ELEMENT) {
                path.pop();
                if ("o".equals(xml.getLocalName()) && Mixed.suspect(loc, voids, kinds, least)) {
                    lines.add(
                        String.format(
                            "The void %s is bound to %d kinds of objects: %s",
                            loc, kinds.size(), String.join(", ", kinds)
                        )
                    );
                }
            }
        }
        return lines;
    }

    private static boolean suspect(
        final String loc, final Set<String> voids, final Set<String> kinds, final String least
    ) {
        return voids.contains(loc) && kinds.size() > 1
            && !Set.of("Φ.bytes", "Φ.string", "Φ.number").contains(least)
            && !kinds.stream().allMatch(kind -> Mixed.LOCAL.matcher(kind).find());
    }

    private static Set<String> voids(final Path facts) throws IOException {
        final Set<String> voids = new HashSet<>(0);
        try (InputStream input = Files.newInputStream(facts)) {
            final XMLStreamReader xml = Mixed.reader(input);
            while (xml.hasNext()) {
                if (xml.next() == XMLStreamConstants.START_ELEMENT
                    && "attr".equals(xml.getLocalName())
                    && "true".equals(xml.getAttributeValue(null, "void"))
                    && !"ρ".equals(xml.getAttributeValue(null, "name"))) {
                    voids.add(xml.getAttributeValue(null, "type"));
                }
            }
        } catch (final XMLStreamException ex) {
            throw new IOException(String.format("Cannot read the facts in %s", facts), ex);
        }
        return voids;
    }

    private static XMLStreamReader reader(final InputStream input) throws XMLStreamException {
        final XMLInputFactory factory = XMLInputFactory.newInstance();
        factory.setProperty(XMLInputFactory.SUPPORT_DTD, false);
        return factory.createXMLStreamReader(input, "UTF-8");
    }
}
