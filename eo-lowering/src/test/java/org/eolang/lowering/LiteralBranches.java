/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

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
     * Condition of the outer fork, as XML of the tree.
     */
    private final String condition;

    /**
     * Ctor.
     *
     * @param directory Directory for the compiled literal
     * @param predicate Condition of the outer fork, as XML of the tree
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
                "    private boolean 𝜎2() { this.chosen = true; return this.negative; }",
                "    private double read() {",
                "        if (!this.chosen) { throw new IllegalStateException(); }",
                "        this.reads++;",
                "        return 6.0d;",
                "    }",
                "    private static final class Broken {",
                "        static double number() { throw new IllegalStateException(); }",
                "    }",
                "    private boolean negative;",
                "    private double number() {",
                "        final java.util.function.DoubleSupplier capture = this::read;",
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
        final String third = "<read of='𝜎3' type='double' params=''/>";
        final String fourth = "<return><read of='𝜎4' type='double' params=''/></return>";
        final String negative = "<fork><test><local name='this.negative' type='boolean'/></test>";
        return new PlacedTree(
            "<main type='Phi'><fork><test>",
            this.condition, "</test><left><return><op λ='L_number_times' type='double'>", third,
            "<const type='double' bytes='40-00-00-00-00-00-00-00'>2.0d</const></op></return></left>",
            "<right><return><op λ='L_number_plus' type='double'>", third,
            "<op λ='L_number_times' type='double'><read of='𝜎7' type='double' params=''/>",
            "<const type='double' bytes='00-00-00-00-00-00-00-00'>0.0d</const></op></op>",
            "</return></right></fork></main>",
            "<slot name='𝜎2' type='boolean' params=''><return>",
            "<raw type='boolean'>this.𝜎2()</raw></return></slot>",
            "<slot name='𝜎4' type='double' params=''><return><pull type='double'/></return></slot>",
            "<slot name='𝜎6' type='double' params=''><return>",
            "<helper class='Broken' type='double'/></return></slot>",
            "<slot name='𝜎3' type='double' params=''>", negative,
            "<left>", fourth, "</left><right>", fourth, "</right></fork></slot>",
            "<slot name='𝜎7' type='double' params=''>", negative,
            "<left><return><read of='𝜎6' type='double' params=''/></return></left>",
            "<right><return>", third, "</return></right></fork></slot>"
        ).body();
    }
}
