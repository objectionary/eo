/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.log.Logger;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.time.Duration;
import java.util.Collection;
import java.util.concurrent.TimeUnit;
import org.cactoos.Proc;
import org.cactoos.proc.IoCheckedProc;
import org.eolang.cache.GlobalCache;
import org.xembly.Directives;
import org.xembly.Xembler;

/**
 * All the work of this module, from the sources of a build to Java atoms.
 *
 * <p>This is the only public class of the module. It checks that the
 * right version of phino is installed, and then runs all the stages, one
 * after another. The work is done on all the objects of the build at once,
 * and not on one file at a time. The reason is that an object in one file
 * often uses objects from other files, and phino has to see all of them
 * together.</p>
 *
 * <p>Because of this, the stages are not separate tools. They depend on
 * each other. The first stage removes the tests from every source. The
 * second stage gives a number to every object that may become an atom,
 * and all the next stages talk about an object only by that number.</p>
 *
 * <p>The stages keep what they make in one home directory, which is given
 * to the constructor, usually {@code target/eo/NN-lowering}:</p>
 *
 * <ul>
 * <li>the home directory itself holds the world and the other files that
 * are made on the way to it, among them {@code atoms.yaml}, the table of
 * the operations phino may write down, where every formation that the
 * planting gave a stub to stands after the atoms of the library;</li>
 * <li>{@code 1-planting}, inside the home directory, holds the copies of the
 * sources, without the tests, and with every {@code T} turned into a copy
 * of {@code throw};</li>
 * <li>{@code 2-protocols}, inside the home directory, holds one protocol file
 * for every entry that phino worked on;</li>
 * <li>a numbered {@code minutes} directory inside the home holds the
 * minutes, which are the same protocols written as indented text, for a
 * person to read, only when they are asked for;</li>
 * <li>a numbered {@code atoms} directory inside the home holds the Java atoms;</li>
 * <li>a numbered {@code patched} directory holds
 * the XMIR files where atoms took the place of the bodies of
 * objects.</li>
 * </ul>
 *
 * <p>The number at the start of the name of a directory tells in which
 * order the stages make these directories.</p>
 *
 * <p>No step can be skipped. The build fails when a stage cannot read what
 * the stage before it wrote, and when phino has the wrong version. If an
 * object were quietly skipped, nobody could explain the Java of the
 * program later.</p>
 *
 * @since 0.64.0
 */
public final class Lowering {

    /**
     * The XMIR files of the build.
     */
    private final Collection<Path> sources;

    /**
     * The directory with the tables of {@code eo:infer},
     * {@code facts.xml} and {@code answers.xml}, which say what the voids
     * hold and what the bodies give.
     */
    private final Path tables;

    /**
     * The home directory of the lowering, usually
     * {@code target/eo/NN-lowering}, where the stages keep what they make.
     */
    private final Path home;

    /**
     * The phino program on this computer.
     */
    private final Phino phino;

    /**
     * The cache, where the protocols are kept from one build to the next.
     */
    private final GlobalCache cache;

    /**
     * The entries that phino is allowed to run on.
     */
    private final Scope scope;

    /**
     * The largest number of steps inside one another that one run of phino
     * on one entry may take.
     */
    private final int steps;

    /**
     * How many times one run of phino may enter the same formation again.
     */
    private final int loops;

    /**
     * How many atoms the first run on one entry may fire before the retry,
     * or zero for no limit.
     */
    private final int firings;

    /**
     * The time budget of every Phino run on one entry.
     */
    private final Duration budget;

    /**
     * Whether every entry gets its minutes too.
     */
    private final boolean minutes;

    /**
     * Whether every atom is rendered in the terse layout.
     */
    private final boolean terse;

    /**
     * Ctor.
     *
     * @param srcs The XMIR files of the build
     * @param tbls The directory with the tables of {@code eo:infer}
     * @param dir The home directory of the lowering, usually {@code target/eo/NN-lowering}
     * @param exe The name of the phino program, or the path to it
     * @param pin The only version of phino that the lowering accepts
     * @param store The cache, where the protocols are kept between builds
     * @param range The entries that phino is allowed to run on
     * @param ceiling The largest number of steps inside one another that one
     *  run of phino may take
     * @param again How many times one run of phino may enter the same
     *  formation again
     * @param span The time budget of one run of phino
     * @param mins Whether every entry gets its minutes too
     */
    public Lowering(
        final Collection<Path> srcs, final Path tbls, final Path dir, final String exe,
        final String pin, final GlobalCache store, final Scope range,
        final int ceiling, final int again, final Duration span, final boolean mins
    ) {
        this(
            srcs, tbls, dir, new Phino(exe, pin), store, range, ceiling, again, 0, span,
            mins, false
        );
    }

    /**
     * Ctor.
     *
     * @param srcs The XMIR files of the build
     * @param tbls The directory with the tables of {@code eo:infer}
     * @param dir The home directory of the lowering, usually {@code target/eo/NN-lowering}
     * @param exe The name of the phino program, or the path to it
     * @param pin The only version of phino that the lowering accepts
     * @param memory The largest memory one run of phino may take, such as
     *  "4G", or "0" when there is no limit
     * @param store The cache, where the protocols are kept between builds
     * @param range The entries that phino is allowed to run on
     * @param ceiling The largest number of steps inside one another that one
     *  run of phino may take
     * @param again How many times one run of phino may enter the same
     *  formation again
     * @param cap How many atoms the first run on one entry may fire before
     *  the retry, or zero for no limit
     * @param span The time budget of one run of phino
     * @param mins Whether every entry gets its minutes too
     * @param terse Whether every atom is rendered in the terse layout
     * @checkstyle ParameterNumberCheck (10 lines)
     */
    public Lowering(
        final Collection<Path> srcs, final Path tbls, final Path dir, final String exe,
        final String pin, final String memory, final GlobalCache store, final Scope range,
        final int ceiling, final int again, final int cap, final Duration span,
        final boolean mins, final boolean terse
    ) {
        this(
            srcs, tbls, dir, new Phino(exe, pin, memory), store, range, ceiling, again, cap,
            span, mins, terse
        );
    }

    /**
     * Ctor.
     *
     * @param srcs The XMIR files of the build
     * @param tbls The directory with the tables of {@code eo:infer}
     * @param dir The home directory of the lowering, usually {@code target/eo/NN-lowering}
     * @param exe The phino program on this computer
     * @param store The cache, where the protocols are kept between builds
     * @param range The entries that phino is allowed to run on
     * @param ceiling The largest number of steps inside one another that one
     *  run of phino may take
     * @param again How many times one run of phino may enter the same
     *  formation again
     * @param cap How many atoms the first run on one entry may fire before
     *  the retry, or zero for no limit
     * @param span The time budget of one run of phino
     * @param mins Whether every entry gets its minutes too
     * @param terse Whether every atom is rendered in the terse layout
     */
    Lowering(
        final Collection<Path> srcs, final Path tbls, final Path dir, final Phino exe,
        final GlobalCache store, final Scope range, final int ceiling,
        final int again, final int cap, final Duration span, final boolean mins,
        final boolean terse
    ) {
        this.sources = srcs;
        this.tables = tbls;
        this.home = dir;
        this.phino = exe;
        this.cache = store;
        this.scope = range;
        this.steps = ceiling;
        this.loops = again;
        this.firings = cap;
        this.budget = span;
        this.minutes = mins;
        this.terse = terse;
    }

    /**
     * Whether the phino program can be started on this computer at all.
     *
     * <p>This method only checks that phino starts and prints its version.
     * It does not check that the version is the right one. A wrong version
     * still makes {@link #exec()} fail.</p>
     *
     * @return TRUE if phino can be started, FALSE if it cannot
     */
    public boolean available() {
        boolean found;
        try {
            this.phino.version();
            found = true;
        } catch (final IOException ex) {
            Logger.debug(
                this, "The binary '%s' cannot be started: %s", this.phino, ex.getMessage()
            );
            found = false;
        }
        return found;
    }

    /**
     * Run all the stages on the whole build.
     *
     * @throws IOException If a file that a stage needs cannot be read or
     *  written
     */
    public void exec() throws IOException {
        this.exec(path -> { });
    }

    /**
     * Run all stages and publish the summary after the caller finishes processing the results.
     *
     * @param finish The caller's final operation on the lowering directory
     * @throws IOException If a stage, the caller, or summary publication fails
     */
    public void exec(final Proc<Path> finish) throws IOException {
        final long start = System.nanoTime();
        final Path summary = this.home.resolve("summary.xml");
        Files.deleteIfExists(summary);
        final String pinned = this.phino.pin();
        final String found;
        try {
            found = this.phino.version();
        } catch (final IOException ex) {
            throw new IllegalStateException(
                String.format(
                    "The binary '%s' cannot run, while lowering needs phino %s",
                    this.phino,
                    pinned
                ),
                ex
            );
        }
        if (!found.equals(pinned)) {
            throw new IllegalStateException(
                String.format(
                    "The binary '%s' is of version %s, while lowering needs phino %s",
                    this.phino,
                    found,
                    pinned
                )
            );
        }
        Logger.info(
            this,
            "Phino %s is found at '%s', lowering %d sources",
            pinned,
            this.phino,
            this.sources.size()
        );
        new Pruning(this.sources).exec(this.home);
        final Directives skipped = new Planting(this.tables).plant(this.home);
        new Merging(this.phino).exec(this.home);
        final Directives entries = new Rendering(this.tables, this.terse).render(
            this.home,
            new Morphing(
                this.phino, this.cache, this.scope, this.steps, this.loops, this.firings,
                this.budget, this.minutes
            ).measure(this.home)
        );
        new Patching(this.sources, this.tables).exec(this.home);
        new IoCheckedProc<>(finish).exec(this.home);
        final Directives report = new Directives().add("summary").attr("phino", found)
            .attr("msec", TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start));
        report.attr("budget", Math.max(1L, this.budget.plusNanos(999_999_999L).toSeconds()))
            .append(entries).append(skipped);
        final Path draft = Files.createTempFile(this.home, "summary-", ".xml");
        try {
            Files.writeString(draft, new Xembler(report).xmlQuietly());
            Files.move(draft, summary, StandardCopyOption.ATOMIC_MOVE);
        } finally {
            Files.deleteIfExists(draft);
        }
    }
}
