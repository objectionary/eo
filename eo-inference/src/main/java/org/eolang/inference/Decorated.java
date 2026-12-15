/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.inference;

import com.jcabi.xml.XML;
import com.jcabi.xml.XMLDocument;
import java.io.FileNotFoundException;
import java.io.IOException;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.function.UnaryOperator;
import org.cactoos.scalar.Sticky;
import org.cactoos.scalar.Unchecked;
import org.eolang.parser.EoSyntax;
import org.w3c.dom.Element;
import org.w3c.dom.Node;

/**
 * The XMIR of a program with the objects that {@link Decoratees} made up,
 * read from its {@code decoratees.xml} (#10228).
 *
 * <p>Applied to the XMIR of one file, it gives every kind found there a
 * {@code φ} that names the object made up for its group, as if the source
 * said {@code Q.a🌵inf-1 > @}. A kind that already has a {@code φ} keeps
 * it, so a file can go through twice. The made-up objects themselves are
 * the XMIR of new files, one top-level object each, with every name of the
 * group bound to {@code T}: the parser writes {@code [] > a} with these
 * names, and the name {@code a} is then changed to the one made up, which
 * no source could spell.</p>
 *
 * @since 0.64.0
 */
public final class Decorated implements UnaryOperator<XML> {

    /**
     * The table of the made-up objects.
     */
    private final Unchecked<XML> table;

    /**
     * Ctor.
     *
     * @param file The file {@code decoratees.xml}
     */
    public Decorated(final Path file) {
        this.table = new Unchecked<>(
            new Sticky<>(
                () -> {
                    if (!file.toFile().exists()) {
                        throw new FileNotFoundException(
                            String.format("There is no table of made-up objects in %s", file)
                        );
                    }
                    return new XMLDocument(file);
                }
            )
        );
    }

    @Override
    public XML apply(final XML xmir) {
        final Map<String, String> made = new HashMap<>(0);
        for (final XML object : this.table.value().nodes("/decoratees/o")) {
            final String loc = object.xpath("@loc").get(0);
            for (final String kind : object.xpath("kind/@loc")) {
                made.put(kind, loc);
            }
        }
        final Node root = xmir.inner().cloneNode(true);
        Decorated.decorate(root, made);
        return new XMLDocument(root);
    }

    /**
     * The made-up objects, each as the XMIR of a file of its own.
     *
     * @return The XMIR, by the locator of the object
     * @throws IOException If the parser fails on the source of an object
     */
    public Map<String, XML> objects() throws IOException {
        final Map<String, XML> found = new LinkedHashMap<>(0);
        for (final XML object : this.table.value().nodes("/decoratees/o")) {
            final String loc = object.xpath("@loc").get(0);
            final StringBuilder source = new StringBuilder("[] > a")
                .append(System.lineSeparator());
            for (final String name : object.xpath("attr/@name")) {
                source.append("  T > ").append(name).append(System.lineSeparator());
            }
            final Node root = new EoSyntax(source.toString()).parsed().inner();
            Decorated.renamed(root, loc);
            found.put(loc, new XMLDocument(root));
        }
        return found;
    }

    private static void decorate(final Node node, final Map<String, String> made) {
        if (node instanceof Element elem && Decorated.kind(elem, made)) {
            final Element phi = elem.getOwnerDocument().createElement("o");
            phi.setAttribute("base", made.get(elem.getAttribute("loc")));
            phi.setAttribute("line", elem.getAttribute("line"));
            phi.setAttribute("loc", String.join(".", elem.getAttribute("loc"), "φ"));
            phi.setAttribute("name", "φ");
            phi.setAttribute("pos", elem.getAttribute("pos"));
            elem.insertBefore(phi, Decorated.after(elem));
        }
        Node kid = node.getFirstChild();
        while (kid != null) {
            Decorated.decorate(kid, made);
            kid = kid.getNextSibling();
        }
    }

    private static boolean kind(final Element elem, final Map<String, String> made) {
        return "o".equals(elem.getNodeName()) && made.containsKey(elem.getAttribute("loc"))
            && !elem.hasAttribute("base") && !Decorated.decorates(elem);
    }

    private static boolean decorates(final Element elem) {
        boolean found = false;
        for (Node kid = elem.getFirstChild(); kid != null; kid = kid.getNextSibling()) {
            if (kid instanceof Element child && "φ".equals(child.getAttribute("name"))) {
                found = true;
                break;
            }
        }
        return found;
    }

    private static Node after(final Element elem) {
        Node found = null;
        for (Node kid = elem.getFirstChild(); kid != null; kid = kid.getNextSibling()) {
            if (kid instanceof Element child && !"∅".equals(child.getAttribute("base"))) {
                found = kid;
                break;
            }
        }
        return found;
    }

    private static void renamed(final Node node, final String loc) {
        if (node instanceof Element elem && "o".equals(node.getNodeName())) {
            final String old = elem.getAttribute("loc");
            if ("Φ.a".equals(old)) {
                elem.setAttribute("name", loc.substring(loc.lastIndexOf('.') + 1));
            }
            if ("Φ.a".equals(old) || old.startsWith("Φ.a.")) {
                elem.setAttribute("loc", String.join("", loc, old.substring("Φ.a".length())));
            }
        }
        for (Node kid = node.getFirstChild(); kid != null; kid = kid.getNextSibling()) {
            Decorated.renamed(kid, loc);
        }
    }
}
