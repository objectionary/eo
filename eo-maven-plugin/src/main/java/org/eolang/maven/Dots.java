/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.github.lombrozo.xnav.Filter;
import com.github.lombrozo.xnav.Xnav;
import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Deque;
import java.util.HashSet;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.stream.Collectors;
import javax.xml.stream.XMLInputFactory;
import javax.xml.stream.XMLStreamConstants;
import javax.xml.stream.XMLStreamException;
import javax.xml.stream.XMLStreamReader;

/**
 * The dispatches of a program whose dot does not fit what they are made on.
 *
 * <p>An object that may be {@code T} is fragile, and a fragile object is
 * dispatched with {@code ?.}, never with the plain dot: {@code x?.foo}, not
 * {@code x.foo}. An object that is never {@code T} is dispatched with the
 * plain dot, since a {@code ?.} there warns of a danger that is not there
 * (#10281). The parser marks every {@code ?.} with {@code @fragile}, and
 * {@code infer} says which places may be {@code T}: their rows in
 * {@code answers.xml} hold a terminator, either right under the row or in
 * one of its sets. A terminator the place only reduces to does not count,
 * since a formation whose {@code @} may be {@code T} is itself an object.
 * A place whose row holds an unknown may be anything, so either dot fits
 * it, and so does a place with no row at all.</p>
 *
 * <p>Every dispatch made on an object is in the XMIR that {@code infer}
 * prepared, with its {@code @line} and {@code @pos}, and the object it is
 * made on is its first child, whose {@code @loc} names its row.</p>
 *
 * @since 0.64.0
 */
final class Dots {

    /**
     * The XMIR prepared for the inference, by the source it is made of.
     */
    private final Map<Path, Path> xmirs;

    /**
     * The directory with {@code answers.xml}.
     */
    private final Path tables;

    /**
     * Ctor.
     *
     * @param prepared The XMIR prepared for the inference, by its source
     * @param dir The directory with {@code answers.xml}
     */
    Dots(final Map<Path, Path> prepared, final Path dir) {
        this.xmirs = prepared;
        this.tables = dir;
    }

    /**
     * One line for every dispatch whose dot does not fit, which says where it
     * is and what is wrong with it.
     *
     * @return The lines, for the log
     * @throws IOException If a table or an XMIR cannot be read
     */
    Collection<String> lines() throws IOException {
        final Set<String> fragile = new HashSet<>(0);
        final Set<String> solid = new HashSet<>(0);
        try (InputStream input = Files.newInputStream(this.tables.resolve("answers.xml"))) {
            Dots.rows(Dots.reader(input), fragile, solid);
        } catch (final XMLStreamException ex) {
            throw new IOException(
                String.format("Cannot read the answers in %s", this.tables), ex
            );
        }
        final Collection<String> lines = new ArrayList<>(0);
        for (final Map.Entry<Path, Path> entry : this.xmirs.entrySet()) {
            if (Files.exists(entry.getValue())) {
                lines.addAll(Dots.misfits(entry.getKey(), entry.getValue(), fragile, solid));
            }
        }
        return lines;
    }

    private static Collection<String> misfits(
        final Path source, final Path xmir, final Set<String> fragile, final Set<String> solid
    ) {
        return new Xnav(xmir).path("//o[starts-with(@base, '.') and o]")
            .map(dispatch -> Dots.misfit(source, dispatch, fragile, solid))
            .flatMap(Optional::stream)
            .collect(Collectors.toList());
    }

    private static Optional<String> misfit(
        final Path source, final Xnav dispatch, final Set<String> fragile, final Set<String> solid
    ) {
        final String receiver = dispatch.elements(Filter.withName("o")).findFirst()
            .flatMap(kid -> kid.attribute("loc").text()).orElse("");
        final boolean marked = dispatch.attribute("fragile").text().isPresent();
        final Optional<String> line;
        if (!marked && fragile.contains(receiver)) {
            line = Optional.of(
                Dots.line(
                    source, dispatch,
                    "may be T, so '.%s' must be '?.%s'"
                )
            );
        } else if (marked && solid.contains(receiver)) {
            line = Optional.of(
                Dots.line(
                    source, dispatch,
                    "is never T, so '?.%s' must be '.%s'"
                )
            );
        } else {
            line = Optional.empty();
        }
        return line;
    }

    private static String line(final Path source, final Xnav dispatch, final String what) {
        final String name = dispatch.attribute("base").text().orElse(".").substring(1);
        return String.format(
            "%s:%s:%s: the object dispatched %s",
            source,
            dispatch.attribute("line").text().orElse("0"),
            dispatch.attribute("pos").text().orElse("0"),
            String.format(what, name, name)
        );
    }

    private static void rows(
        final XMLStreamReader xml, final Set<String> fragile, final Set<String> solid
    ) throws XMLStreamException {
        final Deque<String> path = new ArrayDeque<>(0);
        String loc = "";
        Set<String> marks = new HashSet<>(0);
        while (xml.hasNext()) {
            final int event = xml.next();
            if (event == XMLStreamConstants.START_ELEMENT) {
                final String tag = xml.getLocalName();
                if ("o".equals(tag)) {
                    loc = xml.getAttributeValue(null, "loc");
                    marks = new HashSet<>(0);
                } else if (!path.contains("reduced")) {
                    marks.add(tag);
                }
                path.push(tag);
            } else if (event == XMLStreamConstants.END_ELEMENT) {
                path.pop();
                if ("o".equals(xml.getLocalName())) {
                    Dots.sort(loc, marks, fragile, solid);
                }
            }
        }
    }

    private static void sort(
        final String loc, final Set<String> marks, final Set<String> fragile,
        final Set<String> solid
    ) {
        if (marks.contains("terminator")) {
            fragile.add(loc);
        } else if (!marks.contains("unknown")) {
            solid.add(loc);
        }
    }

    private static XMLStreamReader reader(final InputStream input) throws XMLStreamException {
        final XMLInputFactory factory = XMLInputFactory.newInstance();
        factory.setProperty(XMLInputFactory.SUPPORT_DTD, false);
        return factory.createXMLStreamReader(input, "UTF-8");
    }
}
