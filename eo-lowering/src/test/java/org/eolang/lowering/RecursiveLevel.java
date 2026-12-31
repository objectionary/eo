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
 * Fixture of a static method that calls itself one level deeper, until its
 * depth is more than 15.
 *
 * <p>Every level but the last one adds the capture, which is always 3, to
 * itself, and then adds what the next level gives, twice.</p>
 *
 * @since 0.78.0
 */
final class RecursiveLevel {

    /**
     * Directory in which to compile the generated Java.
     */
    private final Path home;

    /**
     * What a level returns, as XML of the tree.
     */
    private final String value;

    /**
     * Ctor.
     *
     * @param directory Directory for the compiled method
     * @param xml What a level returns, as XML of the tree
     */
    RecursiveLevel(final Path directory, final String xml) {
        this.home = directory;
        this.value = xml;
    }

    /**
     * Run the generated method from a level.
     *
     * @param depth Depth of the first level
     * @return Result and number of reads of the capture
     * @throws Exception If the method cannot be compiled or invoked
     */
    double[] check(final double depth) throws Exception {
        final Path output = Files.createTempDirectory(this.home, "level-");
        final Path source = output.resolve("Recursive.java");
        Files.writeString(
            source,
            String.join(
                System.lineSeparator(),
                "public final class Recursive {",
                "    static double number(double capture, double 𝜎2) { return number(() -> capture, 𝜎2); }",
                "    static double number(java.util.function.DoubleSupplier capture, double 𝜎2) {",
                this.body(),
                "    }",
                "    public static double[] check(double depth) {",
                "        var reads = new java.util.concurrent.atomic.AtomicInteger();",
                "        double result = number(() -> {",
                "            if (depth > 15.0d) { throw new IllegalStateException(); }",
                "            reads.incrementAndGet();",
                "            return 3.0d;",
                "        }, depth);",
                "        return new double[] { result, reads.get() };",
                "    }",
                "}"
            ),
            StandardCharsets.UTF_8
        );
        RenderingTest.compile(source);
        try (URLClassLoader loader = new URLClassLoader(new URL[]{output.toUri().toURL()})) {
            return (double[]) loader.loadClass("Recursive").getMethod("check", double.class)
                .invoke(null, depth);
        }
    }

    private String body() {
        return new PlacedTree(
            "<main type='Phi'><return>", this.value,
            "</return></main><slot name='𝜎4' type='double' params=''><return>",
            "<pull type='double'/></return></slot><slot name='𝜎6' type='double' params=''><return>",
            "<next static='true' type='double'><supplied of='𝜎4' type='double'/>",
            "<op λ='L_number_plus' type='double'><local name='𝜎2' type='double'/>",
            "<const type='double' bytes='3F-F0-00-00-00-00-00-00'>1.0d</const></op></next>",
            "</return></slot><slot name='𝜎7' type='double' params=''><return>",
            "<op λ='L_number_plus' type='double'><op λ='L_number_plus' type='double'>",
            "<read of='𝜎4' type='double' params=''/><read of='𝜎4' type='double' params=''/></op>",
            "<op λ='L_number_plus' type='double'><read of='𝜎6' type='double' params=''/>",
            "<read of='𝜎6' type='double' params=''/></op></op></return></slot>",
            "<slot name='𝜎8' type='double' params=''><fork><test><op λ='L_number_gt' type='boolean'>",
            "<local name='𝜎2' type='double'/>",
            "<const type='double' bytes='40-2E-00-00-00-00-00-00'>15.0d</const></op></test><left><return>",
            "<const type='double' bytes='3F-F0-00-00-00-00-00-00'>1.0d</const></return></left><right>",
            "<return><read of='𝜎7' type='double' params=''/></return></right></fork></slot>"
        ).body();
    }
}
