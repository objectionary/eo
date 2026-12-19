/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import java.util.Set;
import org.apache.maven.plugins.annotations.Parameter;
import org.cactoos.set.SetOf;

/**
 * Shared Maven options for excluding lints.
 *
 * @since 0.64.0
 */
public abstract class MjExclude extends MjSafe {

    /**
     * Lints excluded by Maven configuration.
     */
    private Exclusions exclusions;

    /**
     * Ctor.
     */
    protected MjExclude() {
        this.exclusions = new Exclusions(new SetOf<>(), new SetOf<>(), false);
    }

    /**
     * List of individual lints which must be skipped during the linting.
     *
     * @param names Names of source lints to skip
     * @since 0.57
     */
    @Parameter
    public final void setSkipSourceLints(final Set<String> names) {
        this.exclusions = new Exclusions(
            names, this.exclusions.program(), this.exclusions.bypass()
        );
    }

    /**
     * List of WPA lints which must be skipped during the linting.
     *
     * @param names Names of whole-program lints to skip
     * @since 0.57
     */
    @Parameter
    public final void setSkipProgramLints(final Set<String> names) {
        this.exclusions = new Exclusions(this.exclusions.source(), names, this.exclusions.bypass());
    }

    /**
     * Whether we should skip linting at all.
     *
     * @param skip Whether linting is disabled
     */
    @Parameter(
        alias = "lint.bypass",
        property = "eo.lint.bypass",
        required = true,
        defaultValue = "false"
    )
    public final void setSkipLinting(final boolean skip) {
        this.exclusions = new Exclusions(this.exclusions.source(), this.exclusions.program(), skip);
    }

    /**
     * Lint exclusions for this goal.
     *
     * @return Lint exclusions
     */
    final Exclusions exclusions() {
        return this.exclusions;
    }

    /**
     * Lints excluded by Maven configuration.
     *
     * @param source Individual lints to skip
     * @param program Whole-program lints to skip
     * @param bypass Whether linting is disabled
     */
    record Exclusions(Set<String> source, Set<String> program, boolean bypass) {
    }
}
