/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.jcabi.xml.XML;
import java.util.Collection;
import java.util.LinkedHashSet;

/**
 * The places of EO code that tests can cover.
 *
 * <p>A place is where an object is made that somebody can dataize: a copy of
 * another object, or a formation with a name inside another formation. They
 * are found in the XMIR right after parsing, so lines and positions are those
 * of the source, and nothing is here that is not written there.</p>
 *
 * <p>These are left out:</p>
 *
 * <ul>
 * <li>the formation that the file is about, because it is made once, from
 * Java;</li>
 * <li>a formation without a name, because only what is inside it can be
 * dataized (#7941);</li>
 * <li>a void, because there is nothing in it but a name (#6995, #7377);</li>
 * <li>an atom with everything it declares, because its body is in Java, so its
 * lines say nothing about how much of the EO code was tested (#7055);</li>
 * <li>a test with everything inside.</li>
 * </ul>
 *
 * @since 0.75.0
 */
final class CoverageManifest {

    /**
     * The places of this XMIR, each as {@code loc:line:pos}, which is how a
     * hit is written down when the program runs.
     *
     * <p>An error of the parser has a line and a position too, but no
     * locator, and it is not a place.</p>
     *
     * @param xmir The XMIR of a source, right after parsing
     * @return The places, in the order of the document
     */
    Collection<String> locations(final XML xmir) {
        final Collection<String> found = new LinkedHashSet<>();
        for (final XML located : xmir.nodes(
            "//o[@line and @pos and @loc and (@base or (@name and parent::o)) and not(contains(@loc,'.p🌵')) and not(contains(@loc,'.n🌵')) and not(@base='∅') and not(ancestor-or-self::o[o[@name='λ']])]"
        )) {
            found.add(
                String.format(
                    "%s:%s:%s",
                    located.xpath("./@loc").get(0),
                    located.xpath("./@line").get(0),
                    located.xpath("./@pos").get(0)
                )
            );
        }
        return found;
    }
}
