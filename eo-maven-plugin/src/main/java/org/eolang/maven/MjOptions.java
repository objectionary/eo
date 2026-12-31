/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import java.util.Set;
import org.apache.maven.plugins.annotations.Parameter;
import org.cactoos.set.SetOf;

/**
 * Shared Maven options for binary placement and removal.
 *
 * @since 0.64.0
 */
public abstract class MjOptions extends MjExclude {

    /**
     * Filters for binary placement and removal.
     */
    private Filters filters;

    /**
     * Ctor.
     */
    protected MjOptions() {
        this.filters = new Filters(new SetOf<>("**"), new SetOf<>(), new SetOf<>());
    }

    /**
     * Glob patterns in {@code <placeBinaries>} that select resolved files to place.
     *
     * @param globs Glob patterns
     * @since 0.15
     */
    @Parameter
    public final void setPlaceBinaries(final Set<String> globs) {
        this.filters = new Filters(globs, this.filters.excludes(), this.filters.keeps());
    }

    /**
     * Glob patterns in {@code <skipBinaries>} for resolved files to skip when placing.
     *
     * @param globs Glob patterns
     * @since 0.15
     */
    @Parameter
    public final void setSkipBinaries(final Set<String> globs) {
        this.filters = new Filters(this.filters.includes(), globs, this.filters.keeps());
    }

    /**
     * Glob patterns in {@code <keepBinaries>} for files to retain when unplacing or unspiling.
     *
     * @param globs Glob patterns
     * @see <a href="https://news.eolang.org/2022-07-15-placing-and-unplacing.html">Placing and Unplacing in JAR Artifacts</a>
     * @since 0.24
     */
    @Parameter
    public final void setKeepBinaries(final Set<String> globs) {
        this.filters = new Filters(this.filters.includes(), this.filters.excludes(), globs);
    }

    /**
     * Current placement filters.
     *
     * @return Filters set for this goal
     */
    final Filters binaries() {
        return this.filters;
    }

    /**
     * Binary inclusion, exclusion and retention patterns.
     *
     * @param includes Files eligible for placement
     * @param excludes Files excluded from placement
     * @param keeps Files preserved during removal
     */
    record Filters(Set<String> includes, Set<String> excludes, Set<String> keeps) {
    }
}
