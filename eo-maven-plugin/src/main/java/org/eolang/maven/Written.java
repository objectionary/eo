/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.jcabi.log.Logger;
import java.io.IOException;
import java.nio.file.Path;
import java.util.Collection;

/**
 * Where a transpile writes its Java output, and the report of it.
 *
 * @since 0.77
 */
final class Written {

    /**
     * Generated sources directory.
     */
    private final Path generated;

    /**
     * Whether to transpile tests.
     */
    private final boolean tests;

    /**
     * Directories with the Java sources a human wrote.
     */
    private final Collection<Path> roots;

    /**
     * Configured test source roots.
     */
    private final Path[] testroots;

    /**
     * Ctor.
     *
     * @param generated Generated sources directory
     * @param tests Whether to transpile tests
     * @param roots Directories with the Java sources a human wrote
     * @param testroots Configured test source roots
     */
    Written(
        final Path generated, final boolean tests, final Collection<Path> roots,
        final Path... testroots
    ) {
        this.generated = generated;
        this.tests = tests;
        this.roots = roots;
        this.testroots = testroots.clone();
    }

    /**
     * Java files this run writes into.
     *
     * @return The files
     */
    JavaFiles files() {
        return new JavaFiles(this.generated, this.testroots);
    }

    /**
     * Java files of tests this run writes into, when every object becomes a
     * class of its own.
     *
     * @return The files
     */
    JunitFiles junit() {
        return new JunitFiles(
            this.generated.resolveSibling("generated-test-sources"), this.testroots
        );
    }

    /**
     * Whether a tojo transpiles into test sources.
     *
     * @param tojo The tojo
     * @return True if it does
     */
    boolean tests(final TjForeign tojo) {
        return this.tests && !tojo.discovered();
    }

    /**
     * Create package-info files for the directories this run touched.
     *
     * @param files The Java files this run wrote
     * @return Amount of created files
     * @throws IOException If fails to create a package-info file
     */
    int packages(final JavaFiles files) throws IOException {
        return new PackageInfos(this.generated, this.roots, files.directories()).create();
    }

    /**
     * Log how many Java files this run wrote.
     *
     * @param created Amount of Java files created
     * @param sources Amount of XMIRs given to transpile
     */
    void log(final int created, final int sources) {
        Logger.info(
            this, "Transpiled %d XMIRs, created %d Java files in %[file]s",
            sources, created, this.generated
        );
    }
}
