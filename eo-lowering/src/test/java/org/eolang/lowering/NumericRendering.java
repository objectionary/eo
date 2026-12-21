/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.xml.XMLDocument;
import com.jcabi.xml.XSLDocument;

/**
 * Fixture rendering the numeric representations of pieces of Java.
 *
 * @since 0.78.0
 */
final class NumericRendering {

    /**
     * Java to render.
     */
    private final String java;

    /**
     * Ctor.
     *
     * @param code Java to render
     */
    NumericRendering(final String code) {
        this.java = code;
    }

    /**
     * Render a direct conversion.
     *
     * @return Simplified Java
     */
    String roundtrip() {
        return this.value("eo:round-trip($java)");
    }

    /**
     * Render a numeric read of the result of a join.
     *
     * @return Java of the read
     */
    String join() {
        return this.value(
            String.join(
                "", "eo:literal-code('new BytesOf(this.𝜎2()).asNumber()', ",
                "eo:literal-known(map{",
                "'𝜎1': eo:cached('byte[]', '𝜎1', eo:cast('this.input', 'double', 'byte[]')),",
                "'𝜎2': replace(eo:cached('byte[]', '𝜎2', 'this.𝜎1()'),",
                "'        return this.𝜎2 = this.𝜎1();',",
                "concat('        if (this.negative) {&#10;",
                "            return this.𝜎2 = this.𝜎1();&#10;",
                "        } else {&#10;            ', $java, '&#10;        }'), 'q')",
                "}, map{}))"
            )
        );
    }

    /**
     * Schedule the reads of a recursive level.
     *
     * @return Java statements of the level
     */
    String scheduled() {
        return this.value(
            String.join(
                "",
                "eo:scheduled(concat('        return ', $java, ';&#10;'), map{",
                "'𝜎3': eo:cached('boolean', '𝜎3', 'this.𝜎2 &gt; 15.0d'),",
                "'𝜎4': eo:cached('double', '𝜎4', 'this.𝜎9()'),",
                "'𝜎6': eo:cached('double', '𝜎6', 'new Level((this.𝜎2 + 1.0d)).lambda()'),",
                "'𝜎7': eo:cached('double', '𝜎7', 'this.𝜎4() + this.𝜎4() + this.𝜎6() + this.𝜎6()'),",
                "'𝜎8': replace(eo:cached('double', '𝜎8', '1.0d'),",
                "'        return this.𝜎8 = 1.0d;',",
                "'        if (this.𝜎3()) {&#10;",
                "            return this.𝜎8 = 1.0d;&#10;",
                "        } else {&#10;",
                "            return this.𝜎8 = this.𝜎7();&#10;        }', 'q')",
                "}, '𝜎2', '𝜎9')"
            )
        );
    }

    /**
     * Linearize a division whose operands call a numeric helper.
     *
     * @return Java statements of the region
     */
    String linear() {
        return this.value(
            String.join(
                "",
                "eo:locals('        return this.𝜎7();&#10;', map{",
                "'𝜎1': eo:cached('double', '𝜎1', 'this.read()'),",
                "'𝜎6': eo:cached('double', '𝜎6', 'Helper.number(() -&gt; this.𝜎1(), 4.0d)'),",
                "'𝜎8': eo:cached('double', '𝜎8', 'Helper.number(() -&gt; this.𝜎1(), 4.0d)'),",
                "'𝜎7': eo:cached('double', '𝜎7', $java)",
                "}, ())('')"
            )
        );
    }

    private String value(final String expression) {
        return new XSLDocument(
            String.join(
                "", "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" ",
                "xmlns:eo=\"https://www.eolang.org\" version=\"3.0\">",
                "<xsl:import href=\"/org/eolang/lowering/rendering.xsl\"/>",
                "<xsl:param name=\"java\"/>",
                "<xsl:template match=\"/\"><result>",
                "<xsl:value-of select=\"", expression, "\"/>",
                "</result></xsl:template></xsl:stylesheet>"
            )
        ).with(new Hrefs()).with("java", this.java)
            .transform(new XMLDocument("<input/>"))
            .xpath("string(/result)").get(0);
    }
}
