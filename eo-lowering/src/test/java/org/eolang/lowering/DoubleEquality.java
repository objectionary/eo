/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.xml.XMLDocument;
import com.jcabi.xml.XSLDocument;
import java.io.IOException;
import java.lang.reflect.Method;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collection;
import org.cactoos.Text;
import org.cactoos.io.ResourceOf;
import org.cactoos.text.Split;
import org.cactoos.text.TextOf;

/**
 * Generated comparison of two numbers that are both proven to be doubles,
 * checked against the answers of EO in a table of cases.
 *
 * @since 0.78.0
 */
final class DoubleEquality {

    /**
     * Directory for the generated Java.
     */
    private final Path home;

    /**
     * The λ that compares the two doubles.
     */
    private final String lambda;

    /**
     * Ctor.
     *
     * @param directory Directory for the compiled equality
     * @param atom The λ that compares the two doubles
     */
    DoubleEquality(final Path directory, final String atom) {
        this.home = directory;
        this.lambda = atom;
    }

    /**
     * The cases of a table where the generated method answers otherwise.
     *
     * <p>Every line of the table holds the hexadecimal bits of the left
     * double, the bits of the right one, and what EO answers.</p>
     *
     * @param table Name of the table among the test resources
     * @return Lines the generated method disagrees with
     * @throws Exception If the equality cannot be compiled or invoked
     */
    Collection<String> mismatches(final String table) throws Exception {
        final Collection<String> wrong = new ArrayList<>(0);
        try (
            URLClassLoader loader = new URLClassLoader(new URL[]{this.compiled().toUri().toURL()})
        ) {
            final Method check = loader.loadClass("Equality").getMethod(
                "check", long.class, long.class
            );
            for (final Text line : new Split(
                new TextOf(new ResourceOf(String.format("org/eolang/lowering/%s", table))), "\\R"
            )) {
                final String[] cells = line.asString().split(",", -1);
                final Object answer = check.invoke(
                    null, Long.parseUnsignedLong(cells[0], 16), Long.parseUnsignedLong(cells[1], 16)
                );
                if (!answer.equals(Boolean.valueOf(cells[2]))) {
                    wrong.add(line.asString());
                }
            }
        }
        return wrong;
    }

    private Path compiled() throws IOException {
        final Path source = this.home.resolve("Equality.java");
        Files.writeString(
            source,
            String.join(
                System.lineSeparator(),
                "public final class Equality {",
                "    private long left;",
                "    private long right;",
                "    double 𝜎1() { return Double.longBitsToDouble(this.left); }",
                "    double 𝜎2() { return Double.longBitsToDouble(this.right); }",
                new XSLDocument(
                    String.join(
                        "",
                        "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ",
                        "xmlns:eo='https://www.eolang.org' version='3.0'>",
                        "<xsl:import href='/org/eolang/lowering/rendering.xsl'/>",
                        "<xsl:template match='/'><method>",
                        "<xsl:variable name='main' as='element()'><main type='Phi'><return>",
                        "<xsl:sequence select=\"eo:call('𝜎3')\"/></return></main></xsl:variable>",
                        "<xsl:variable name='sides' as='element()*'>",
                        "<slot name='𝜎1' type='double' params=''><return><raw type='double'/></return></slot>",
                        "<slot name='𝜎2' type='double' params=''><return><raw type='double'/></return></slot>",
                        "</xsl:variable><xsl:variable name='tree' select=\"eo:named(eo:planting(($main, $sides, eo:computing-slot('𝜎3'))))\"/>",
                        "<xsl:value-of select=\"eo:method(eo:placed($tree, '𝜎3')/tree/slot[@name = '𝜎3'], '    ')\"/>",
                        "</method></xsl:template></xsl:stylesheet>"
                    )
                ).with(new Hrefs()).transform(
                    new XMLDocument(
                        String.join(
                            "",
                            "<protocol><evaluate λ='L_number_floor'>",
                            "<minted symbol='𝜎1'>𝜎8</minted></evaluate>",
                            "<evaluate λ='L_number_floor'><minted symbol='𝜎2'>𝜎9</minted></evaluate>",
                            String.format(
                                "<evaluate λ='%s'><minted symbol='𝜎3'>𝜎1 𝜎2</minted></evaluate>",
                                this.lambda
                            ),
                            "</protocol>"
                        )
                    )
                ).xpath("/method/text()").get(0),
                "    public static boolean check(long left, long right) {",
                "        Equality test = new Equality();",
                "        test.left = left;",
                "        test.right = right;",
                "        return test.𝜎3();",
                "    }",
                "}"
            ),
            StandardCharsets.UTF_8
        );
        RenderingTest.compile(source);
        return this.home;
    }
}
