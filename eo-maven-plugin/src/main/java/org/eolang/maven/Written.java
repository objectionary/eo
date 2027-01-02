/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.jcabi.log.Logger;
import java.nio.file.Path;
import java.util.Collection;
import java.util.concurrent.ConcurrentHashMap;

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
     * Configured test source roots.
     */
    private final Path[] roots;

    /**
     * The files of this run, of both kinds.
     */
    private final Collection<Path> fresh;

    /**
     * Ctor.
     *
     * @param generated Generated sources directory
     * @param tests Whether to transpile tests
     * @param roots Configured test source roots
     */
    Written(final Path generated, final boolean tests, final Path... roots) {
        this.generated = generated;
        this.tests = tests;
        this.roots = roots.clone();
        this.fresh = ConcurrentHashMap.newKeySet();
    }

    /**
     * Java files this run writes into.
     *
     * @return The files
     */
    JavaFiles files() {
        return new JavaFiles(this.generated, this.fresh);
    }

    /**
     * Java files of tests this run writes into.
     *
     * @return The files
     */
    JunitFiles junit() {
        return new JunitFiles(
            this.generated.resolveSibling("generated-test-sources"), this.fresh, this.roots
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
