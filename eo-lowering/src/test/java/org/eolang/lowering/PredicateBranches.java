/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.xml.XMLDocument;
import com.jcabi.xml.XSLDocument;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * Generated predicates with a counted left operand and a failing right operand.
 *
 * @since 0.69.0
 */
final class PredicateBranches {

    /**
     * Directory for the generated Java.
     */
    private final Path home;

    /**
     * Ctor.
     *
     * @param directory Directory for the compiled predicate
     */
    PredicateBranches(final Path directory) {
        this.home = directory;
    }

    /**
     * Evaluate the predicate and its branches.
     *
     * @param value Left operand
     * @return Predicate results, encoded bytes and number of reads
     * @throws Exception If the predicate cannot be compiled or invoked
     */
    int[] check(final boolean value) throws Exception {
        final String methods = new XSLDocument(
            String.join(
                "",
                "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ",
                "xmlns:eo='https://www.eolang.org' version='3.0'>",
                "<xsl:import href='/org/eolang/lowering/rendering.xsl'/>",
                "<xsl:template match='/'><methods>",
                "<xsl:variable name='names' select=\"('𝜎3', '𝜎4', '𝜎5')\"/>",
                "<xsl:variable name='main' as='element()'><main type='Phi'><return><call java='all'>",
                "<xsl:sequence select='$names ! eo:call(.)'/></call></return></main></xsl:variable>",
                "<xsl:variable name='sides' as='element()*'>",
                "<slot name='𝜎1' type='byte[]' params=''><return><raw type='byte[]'/></return></slot>",
                "<slot name='𝜎2' type='byte[]' params=''><return><raw type='byte[]'/></return></slot>",
                "</xsl:variable>",
                "<xsl:variable name='tree' select='eo:named(eo:planting(($main, $sides, $names ! eo:computing-slot(.))))'/>",
                "<xsl:for-each select='eo:placed($tree, $names)/tree/slot[@name = $names]'>",
                "<xsl:value-of select=\"eo:method(., '    ')\"/>",
                "</xsl:for-each>",
                "byte[] bytes() { return <xsl:value-of select=\"eo:printed(eo:value('𝜎4', 'byte[]'))\"/>; }",
                "</methods></xsl:template></xsl:stylesheet>"
            )
        ).with(new Hrefs()).transform(
            new XMLDocument(
                String.join(
                    "",
                    "<protocol><evaluate λ='L_bool_and'>",
                    "<minted symbol='𝜎3'>𝜎1 𝜎2</minted></evaluate>",
                    "<joined symbol='𝜎4' on='𝜎3' left='𝜎3' right='00-'/>",
                    "<joined symbol='𝜎5' on='𝜎4' left='𝜎4' right='01-'/></protocol>"
                )
            )
        ).xpath("/methods/text()").get(0);
        final Path source = this.home.resolve("Predicate.java");
        Files.writeString(
            source,
            String.join(
                System.lineSeparator(),
                "public final class Predicate {",
                "    private int reads;",
                "    private boolean value;",
                "    byte[] 𝜎1() { ++this.reads; return new byte[] {(byte) (this.value ? -1 : 0)}; }",
                "    byte[] 𝜎2() {",
                "        if (!this.value) { throw new IllegalStateException(); }",
                "        return new byte[] {-1};",
                "    }",
                methods,
                "    public static int[] check(boolean value) {",
                "        Predicate test = new Predicate();",
                "        test.value = value;",
                "        boolean first = test.𝜎3();",
                "        boolean second = test.𝜎4();",
                "        return new int[] {first ? -1 : 0, second ? -1 : 0, test.bytes()[0], test.𝜎5()[0], test.reads};",
                "    }",
                "}"
            ),
            StandardCharsets.UTF_8
        );
        RenderingTest.compile(source);
        try (URLClassLoader loader = new URLClassLoader(new URL[]{this.home.toUri().toURL()})) {
            return (int[]) loader.loadClass("Predicate").getMethod("check", boolean.class)
                .invoke(null, value);
        }
    }
}
