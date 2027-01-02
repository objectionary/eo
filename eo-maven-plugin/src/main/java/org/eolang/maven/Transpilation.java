/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.jcabi.log.Logger;
import com.jcabi.xml.XML;
import com.yegor256.xsline.Shift;
import com.yegor256.xsline.StClasspath;
import com.yegor256.xsline.TrClasspath;
import com.yegor256.xsline.TrDefault;
import com.yegor256.xsline.TrJoined;
import com.yegor256.xsline.TrLambda;
import com.yegor256.xsline.Train;
import com.yegor256.xsline.Xsline;
import io.github.sekator778.seqdir.Seqdir;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.HashMap;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.Stream;
import org.eolang.cache.CachePath;
import org.eolang.cache.Caching;
import org.eolang.parser.TrFull;

/**
 * The XSL train that turns an XMIR into Java, and the cache key of its output.
 *
 * <p>The train is the same for every XMIR of a build, so it is compiled once
 * per thread and reused. The key tells a cached result of an earlier build
 * apart from the one this train would produce now.</p>
 *
 * @todo #10560:90min Make four options work with the new runtime. They are
 *  {@code eo.transpile.located}, {@code eo.transpile.coverage},
 *  {@code eo.transpile.xmir} and {@code eo.transpile.superclass}. They are in
 *  the key of the cache, but no sheet gets them, so nothing changes when one of
 *  them is set. Their tests in {@code MjTranspileTest} and
 *  {@code TranspilationTest} have to come back with them.
 * @since 0.62.0
 */
final class Transpilation {

    /**
     * The XSL steps that make a Java class out of every object of a file, in
     * their order. Both the train and its fingerprint in {@link #version()}
     * are made of this list.
     */
    static final String[] XSLS = {
        "/org/eolang/maven/transpile/name-classes.xsl",
        "/org/eolang/maven/transpile/junit-class.xsl",
        "/org/eolang/maven/transpile/owners.xsl",
        "/org/eolang/maven/transpile/flat-classes.xsl",
        "/org/eolang/maven/transpile/members.xsl",
        "/org/eolang/maven/transpile/void-names.xsl",
        "/org/eolang/maven/transpile/literals.xsl",
        "/org/eolang/maven/transpile/long-bytes.xsl",
        "/org/eolang/maven/transpile/ready-objects.xsl",
        "/org/eolang/maven/transpile/arguments.xsl",
        "/org/eolang/maven/transpile/expressions.xsl",
        "/org/eolang/maven/transpile/take-cases.xsl",
        "/org/eolang/maven/transpile/take-groups.xsl",
        "/org/eolang/maven/transpile/print-classes.xsl",
    };

    /**
     * The XSL steps that make {@code Q} and the classes of directories out of
     * the {@link Tops} of a program. Only the first one differs from
     * {@link #XSLS}: after it, {@code Q} is a class with members,
     * as any other.
     */
    static final String[] DIRECTORIES = {
        "/org/eolang/maven/transpile/directories.xsl",
        "/org/eolang/maven/transpile/members.xsl",
        "/org/eolang/maven/transpile/void-names.xsl",
        "/org/eolang/maven/transpile/literals.xsl",
        "/org/eolang/maven/transpile/long-bytes.xsl",
        "/org/eolang/maven/transpile/ready-objects.xsl",
        "/org/eolang/maven/transpile/arguments.xsl",
        "/org/eolang/maven/transpile/expressions.xsl",
        "/org/eolang/maven/transpile/take-cases.xsl",
        "/org/eolang/maven/transpile/take-groups.xsl",
        "/org/eolang/maven/transpile/print-classes.xsl",
    };

    /**
     * The sheets that those of {@link #XSLS} import or include. They are in the
     * fingerprint of {@link #version()} too, otherwise nobody would notice
     * that one of them has changed (see #6032).
     */
    static final String[] IMPORTS = {
        "/org/eolang/parser/_funcs.xsl",
        "/org/eolang/parser/_specials.xsl",
        "/org/eolang/lowering/_class-names.xsl",
        "/org/eolang/maven/transpile/_octets.xsl",
        "/org/eolang/maven/transpile/_java-text.xsl",
        "/org/eolang/maven/transpile/_print-members.xsl",
        "/org/eolang/maven/transpile/_print-take.xsl",
        "/org/eolang/maven/transpile/_print-tests.xsl",
        "/org/eolang/maven/transpile/_print-with.xsl",
    };

    /**
     * The trains, a few per thread, each with a key that says how it was made.
     *
     * <p>A single shared instance is deliberately avoided: {@link TrClasspath}
     * and {@link StClasspath} compile their XSL stylesheets lazily on
     * first use, and that lazy compilation is not thread-safe. Sharing one
     * instance across the {@link Threaded} worker pool races on the same
     * underlying compilation cache and can produce truncated or garbled
     * Java output. Keeping one instance per thread still lets each worker
     * thread reuse its own compiled stylesheets across the sources it
     * processes.</p>
     */
    private static final ThreadLocal<Map<String, Train<Shift>>> TRAINS =
        ThreadLocal.withInitial(HashMap::new);

    /**
     * Which optional diagnostic artifacts to emit while transpiling.
     */
    private final Tracking tracking;

    /**
     * Whether a program writes down which of its objects were dataized.
     */
    private final boolean coverage;

    /**
     * The class that a generated class extends.
     */
    private final String superclass;

    /**
     * How many seconds a single generated test may run.
     */
    private final long deadline;

    /**
     * How much memory a single generated test may allocate, the way
     * {@code -Xmx} writes it.
     */
    private final String memory;

    /**
     * File where XSL measurements are stored.
     */
    private final Path measures;

    /**
     * The target directory of the build, where tracked steps leave their XMIRs.
     */
    private final Path target;

    /**
     * Ctor.
     *
     * @param diagnostics Which diagnostic artifacts to emit while transpiling
     * @param cvrg Whether a program writes down which of its objects were dataized
     * @param base The class that a generated class extends
     * @param seconds How many seconds a single generated test may run
     * @param size How much memory a single generated test may allocate
     * @param measures Path to the file where XSL measurements are stored
     * @param dir The target directory of the build
     */
    Transpilation(
        final Tracking diagnostics,
        final boolean cvrg,
        final String base,
        final long seconds,
        final String size,
        final Path measures,
        final Path dir
    ) {
        this.tracking = diagnostics;
        this.coverage = cvrg;
        this.superclass = base;
        this.deadline = seconds;
        this.memory = size;
        this.measures = measures;
        this.target = dir;
    }

    /**
     * The part of a key in the cache that is the same for every file of a
     * build: a fingerprint of all sheets and the options that change what
     * the sheets give.
     *
     * <p>The version of the plugin is not here, {@link Caching} adds it. It
     * stays the same while the plugin is under development, and that is why the
     * sheets are here (see #5578). Whether the XMIR of every step is asked for
     * is here too, because Java from the cache leaves no such XMIRs (see
     * #7628).</p>
     *
     * @return The version segment for {@link CachePath}
     */
    String version() {
        return String.format(
            "%s-%b-%b-%b-%b-%s-%d-%s",
            new Fingerprint(
                Stream.concat(
                    Arrays.stream(Transpilation.XSLS), Arrays.stream(Transpilation.IMPORTS)
                ).toArray(String[]::new)
            ).get(),
            this.tracking.locations(), this.tracking.steps(), this.tracking.xmir(),
            this.coverage, this.superclass,
            this.deadline, this.memory
        );
    }

    /**
     * Whether the XMIR of every step is written down.
     *
     * <p>A build that asks for them wants to read them, and a cached
     * transpilation writes none: the dumps are made by the train and the
     * cache hands back its stored answer without running it (#7724).</p>
     *
     * @return True if the steps are tracked
     */
    boolean steps() {
        return this.tracking.steps();
    }

    /**
     * Build XSL transformation function for a source file.
     * If transformation steps are tracked - creates a new {@link Xsline}
     * for every XMIR in purpose of thread safety.
     *
     * @param name Name of the object the source XMIR holds
     * @return XSL transformation function
     * @throws IOException If the directory for the steps cannot be numbered
     */
    Function<XML, XML> forSource(final String name) throws IOException {
        return this.transformation(
            Transpilation.classes(this.deadline, this.memory), name
        );
    }

    /**
     * Build XSL transformation function that makes {@code Q} and the classes
     * of directories out of {@link Tops}.
     *
     * @return XSL transformation function
     * @throws IOException If the directory for the steps cannot be numbered
     */
    Function<XML, XML> forTops() throws IOException {
        return this.transformation(Transpilation.directories(), "Q");
    }

    private Function<XML, XML> transformation(final Train<Shift> train, final String name)
        throws IOException {
        final Train<Shift> measured = this.measured(train);
        final Function<XML, XML> func;
        if (this.tracking.steps()) {
            final Path dir = new Place(name).make(
                new Seqdir(this.target, 2).dirs().once("pre-transpile"), ""
            );
            func = xml -> new Xsline(new TrSpy(measured, dir)).pass(xml);
        } else {
            func = new Xsline(measured)::pass;
        }
        return func;
    }

    private Train<Shift> measured(final Train<Shift> base) {
        final Path parent = this.measures.toAbsolutePath().getParent();
        if (parent.toFile().mkdirs()) {
            Logger.debug(this, "Directory created for %[file]s", this.measures);
        }
        if (!Files.exists(parent)) {
            throw new IllegalArgumentException(
                String.format(
                    "For some reason, the directory %s is absent, can't write measures to %s",
                    parent,
                    this.measures
                )
            );
        }
        if (Files.isDirectory(this.measures)) {
            throw new IllegalArgumentException(
                String.format(
                    "This is not a file but a directory, can't write to it: %s",
                    this.measures
                )
            );
        }
        return new TrLambda(
            base,
            shift -> new StMeasured(shift, this.measures)
        );
    }

    private static Train<Shift> classes(final long seconds, final String size) {
        final int last = Transpilation.XSLS.length - 1;
        return Transpilation.TRAINS.get().computeIfAbsent(
            String.format("classes|%d|%s", seconds, size),
            ignored -> new TrFull(
                new TrJoined<>(
                    new TrClasspath<>(Arrays.copyOf(Transpilation.XSLS, last)).back(),
                    new TrDefault<>(
                        new StClasspath(
                            Transpilation.XSLS[last],
                            String.format("disclaimer %s", new Disclaimer()),
                            String.format("deadline %d", seconds),
                            String.format("maxmem %s", size)
                        )
                    )
                )
            )
        );
    }

    /**
     * The train of {@link #DIRECTORIES}. It gets no {@link Disclaimer}, because
     * that one has the time of the build in it: {@code Q} would be a new
     * file in every build, and {@code javac} would compile everything again.
     *
     * @return The train
     */
    private static Train<Shift> directories() {
        return Transpilation.TRAINS.get().computeIfAbsent(
            "directories",
            ignored -> new TrFull(new TrClasspath<>(Transpilation.DIRECTORIES).back())
        );
    }
}
