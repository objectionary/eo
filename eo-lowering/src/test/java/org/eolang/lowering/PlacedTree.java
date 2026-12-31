/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.xml.XMLDocument;
import com.jcabi.xml.XSLDocument;

/**
 * Fixture that prints Java from the tree the lowering builds of a protocol.
 *
 * <p>The tree is the XML that stands between what phino says about an
 * object and the Java of the atom. It has one "main", which is the body of
 * the atom, and a "slot" for every value that body reads.</p>
 *
 * @since 0.78.0
 */
final class PlacedTree {

    /**
     * The main and the slots, as XML.
     */
    private final String slots;

    /**
     * Ctor.
     *
     * @param xml The main and the slots, as XML
     */
    PlacedTree(final String... xml) {
        this(String.join("", xml));
    }

    /**
     * Ctor.
     *
     * @param xml The main and the slots, as XML
     */
    private PlacedTree(final String xml) {
        this.slots = xml;
    }

    /**
     * Print the body of the atom, once every value has its place.
     *
     * @return Java statements of the body
     */
    String body() {
        return new XSLDocument(
            String.join(
                "", "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" ",
                "xmlns:eo=\"https://www.eolang.org\" version=\"3.0\">",
                "<xsl:import href=\"/org/eolang/lowering/rendering.xsl\"/>",
                "<xsl:template match=\"/\"><result>",
                "<xsl:value-of select=\"eo:stated(eo:placed(eo:named(/), ())/tree/main/*, '')\"/>",
                "</result></xsl:template></xsl:stylesheet>"
            )
        ).with(new Hrefs())
            .transform(new XMLDocument(String.format("<tree>%s</tree>", this.slots)))
            .xpath("string(/result)").get(0);
    }
}
