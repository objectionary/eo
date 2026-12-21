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
 * Fixture of a numeric literal whose nested branches share a read.
 *
 * @since 0.69.0
 */
final class LiteralBranches {

    /**
     * Directory in which to compile the generated Java.
     */
    private final Path home;

    /**
     * Condition of the outer fork.
     */
    private final String condition;

    /**
     * Ctor.
     *
     * @param directory Directory for the compiled literal
     * @param predicate Java condition of the outer fork
     */
    LiteralBranches(final Path directory, final String predicate) {
        this.home = directory;
        this.condition = predicate;
    }

    /**
     * Run the selected arm of the generated literal.
     *
     * @param negative Whether to choose the first arm
     * @return Result and number of reads
     * @throws Exception If the literal cannot be compiled or invoked
     */
    double[] check(final boolean negative) throws Exception {
        final Path output = Files.createTempDirectory(this.home, "literal-");
        final Path source = output.resolve("Branch.java");
        Files.writeString(
            source,
            String.join(
                System.lineSeparator(),
                "public final class Branch {",
                "    private int reads;",
                "    private boolean chosen;",
                "    private boolean choose() { this.chosen = true; return this.negative; }",
                "    private double read() {",
                "        if (!this.chosen) { throw new IllegalStateException(); }",
                "        this.reads++;",
                "        return 6.0d;",
                "    }",
                "    private double fail() { throw new IllegalStateException(); }",
                "    private boolean negative;",
                "    private double number() {",
                this.body(),
                "    }",
                "    public static double[] check(boolean negative) {",
                "        Branch branch = new Branch();",
                "        branch.negative = negative;",
                "        return new double[] { branch.number(), branch.reads };",
                "    }",
                "}"
            ),
            StandardCharsets.UTF_8
        );
        RenderingTest.compile(source);
        try (URLClassLoader loader = new URLClassLoader(new URL[]{output.toUri().toURL()})) {
            return (double[]) loader.loadClass("Branch").getMethod("check", boolean.class)
                .invoke(null, negative);
        }
    }

    /**
     * Render the numeric body.
     *
     * @return Java statements of the numeric literal
     */
    String body() {
        return new XSLDocument(
            String.join(
                "",
                "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" ",
                "xmlns:eo=\"https://www.eolang.org\" version=\"3.0\">",
                "<xsl:import href=\"/org/eolang/lowering/rendering.xsl\"/>",
                "<xsl:template match=\"/\"><body>",
                "<xsl:value-of select=\"eo:literal-schedule('        return this.𝜎8();&#10;', map{",
                "'𝜎4': eo:cached('double', '𝜎4', 'this.read()'),",
                "'𝜎3': replace(eo:cached('double', '𝜎3', '1.0d'),",
                "'        return this.𝜎3 = 1.0d;',",
                "'        if (this.negative) {&#10;",
                "            return this.𝜎3 = this.𝜎4();&#10;",
                "        } else {&#10;",
                "            return this.𝜎3 = this.𝜎4();&#10;        }', 'q'),",
                "'𝜎5': eo:cached('double', '𝜎5', 'this.𝜎3() * 2.0d'),",
                "'𝜎6': eo:cached('double', '𝜎6', 'this.fail()'),",
                "'𝜎7': replace(eo:cached('double', '𝜎7', '1.0d'),",
                "'        return this.𝜎7 = 1.0d;',",
                "'        if (this.negative) {&#10;",
                "            return this.𝜎7 = this.𝜎6();&#10;",
                "        } else {&#10;",
                "            return this.𝜎7 = this.𝜎3();&#10;        }', 'q'),",
                "'𝜎8': replace(eo:cached('double', '𝜎8', '1.0d'),",
                "'        return this.𝜎8 = 1.0d;',",
                "'        if (", this.condition, ") {&#10;",
                "            return this.𝜎8 = this.𝜎5();&#10;",
                "        } else {&#10;",
                "            return this.𝜎8 = this.𝜎3() + this.𝜎7() * 0.0d;&#10;        }', 'q')",
                "})?body\"/>",
                "</body></xsl:template></xsl:stylesheet>"
            )
        ).with(new Hrefs()).transform(new XMLDocument("<input/>"))
            .xpath("string(/body)").get(0);
    }
}
