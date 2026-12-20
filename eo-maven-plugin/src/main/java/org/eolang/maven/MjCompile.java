/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import io.github.sekator778.seqdir.Seqdir;
import java.io.IOException;
import org.apache.maven.plugins.annotations.LifecyclePhase;
import org.apache.maven.plugins.annotations.Mojo;

/**
 * Compile and lint all EO files.
 *
 * <p>This goal combines {@link MjAssemble}, {@link MjLint}, {@link MjMerge},
 * {@link MjResolve} and {@link MjPlace} goals.
 * See their documentation to find out more details.
 * The {@link MjCompile} is useful to run the whole compilation process in one go without
 * the need to call each goal separately.</p>
 *
 * <p>The merge happens right after the lint, so that every goal between this
 * one and {@link MjTranspile} that reads an object through its tojo, such as
 * {@link MjDealpha} and {@link MjLower}, reads it in the shape it will be
 * compiled in and not in the shape the parser left. A project therefore
 * never has to name {@code merge} between them, and naming it changes
 * nothing: a member already inside its object is not moved again.</p>
 *
 * <p>{@link MjInfer} reads the files the parser wrote, one per source,
 * and not the merged ones, for the reasons its own documentation gives. Its
 * tables still fit the merged objects: the parser gives every object the
 * locator it will carry once it is inside its package object, and the merge
 * moves none of them.</p>
 *
 * @since 0.52
 */
@Mojo(
    name = "compile",
    defaultPhase = LifecyclePhase.PROCESS_SOURCES,
    threadSafe = true
)
public final class MjCompile extends MjOptions {

    /**
     * Ctor.
     */
    public MjCompile() {
        // nothing
    }

    @Override
    public void exec() throws IOException {
        try (
            TjsForeign tojos = this.tojos();
            TjsForeign compile = this.compileTojos();
            TjsPlaced placed = this.placed()
        ) {
            final Exclusions ignored = this.exclusions();
            new Compiling(
                this.assembling(tojos),
                new Linting(
                    tojos,
                    compile,
                    this.target.toPath(),
                    this.cache.toPath(),
                    !this.uncached,
                    this.plugin.getVersion(),
                    ignored.source(),
                    ignored.program(),
                    this.experimental,
                    this.failOnWarning,
                    this.lintAsPackage,
                    ignored.bypass()
                ),
                new Merging(
                    tojos,
                    this.target.toPath()
                ),
                new Resolving(
                    tojos,
                    this.target.toPath(),
                    new CentralMaven(this.system, this.session, this.repositories),
                    this.discover,
                    this.zeros,
                    this.jna,
                    this.ignoreRuntime,
                    this.runtime(),
                    this.conflicts
                ),
                new Placing(
                    placed,
                    new Seqdir(this.target.toPath(), 2).dirs().once("resolve"),
                    this.classes.toPath(),
                    this.binaries().includes(),
                    this.binaries().excludes(),
                    !this.preserved
                )
            ).exec();
        }
    }
}
