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
import java.util.Collection;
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
 * @since 0.62.0
 */
final class Transpilation {

    /**
     * The XSL step that builds the classes and, when asked, puts the XMIR of
     * every object into them; the only step before {@code purify.xsl} that
     * takes a parameter.
     */
    static final String CLASSES = "/org/eolang/maven/transpile/classes.xsl";

    /**
     * The XSL steps of the transpile train, in order, ending with
     * {@code purify.xsl} and {@code to-java.xsl}, which take
     * parameters, as {@link #CLASSES} does. Kept as a single list so both the train in
     * {@link #compiled(boolean, boolean, boolean, String, long, String, Path)} and the cache-key
     * fingerprint in {@link #version()} are derived from the same source.
     */
    static final String[] XSLS = {
        "/org/eolang/maven/transpile/recursion-to-cps.xsl",
        "/org/eolang/parser/parse/set-locators.xsl",
        "/org/eolang/maven/transpile/set-original-names.xsl",
        Transpilation.CLASSES,
        "/org/eolang/maven/transpile/tests.xsl",
        "/org/eolang/maven/transpile/anonymous-to-nested.xsl",
        "/org/eolang/maven/transpile/package.xsl",
        "/org/eolang/maven/transpile/attrs.xsl",
        "/org/eolang/maven/transpile/data.xsl",
        "/org/eolang/maven/transpile/recursion-to-loop.xsl",
        "/org/eolang/maven/transpile/purify.xsl",
        "/org/eolang/maven/transpile/to-java.xsl",
    };

    /**
     * The XSL steps of the train that makes a Java class out of every object,
     * for the runtime where {@code Phi} is an interface. It will replace
     * {@link #XSLS} together with the old runtime. Until then a build uses it
     * only when {@link MjTranspile} is asked to.
     */
    static final String[] CLASS_PER_OBJECT = {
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
     * {@link #CLASS_PER_OBJECT}: after it, {@code Q} is a class with members,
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
     * Classpath resources {@code xsl:import}-ed or {@code xsl:include}-d by
     * one or more of {@link #XSLS} or {@link #CLASS_PER_OBJECT}, so their
     * content must also be folded into the
     * cache-key fingerprint in {@link #version()} — editing one of these
     * shared libraries changes the actual transpile output just as much
     * as editing a top-level stylesheet does, but leaves {@link #XSLS}
     * itself unchanged (see #6032). Not part of {@link #XSLS} itself
     * because that array is also used verbatim to build the actual XSL
     * train in {@link #compiled(boolean, boolean, boolean, String, long, String, Path)}, where its
     * last two elements are special-cased as {@code purify.xsl} and
     * {@code to-java.xsl}.
     */
    static final String[] IMPORTS = {
        "/org/eolang/parser/_funcs.xsl",
        "/org/eolang/parser/_specials.xsl",
        "/org/eolang/maven/transpile/_recursion.xsl",
        "/org/eolang/lowering/_java-names.xsl",
        "/org/eolang/lowering/_class-names.xsl",
        "/org/eolang/maven/transpile/_octets.xsl",
        "/org/eolang/maven/transpile/_java-text.xsl",
        "/org/eolang/maven/transpile/_print-members.xsl",
        "/org/eolang/maven/transpile/_print-take.xsl",
        "/org/eolang/maven/transpile/_print-tests.xsl",
        "/org/eolang/maven/transpile/_print-with.xsl",
    };

    /**
     * Parsing trains with XSLs, one per thread, keyed by whether source
     * locations are tracked.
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
     * Whether located objects are wrapped into {@code PhCoverage}.
     */
    private final boolean coverage;

    /**
     * The class that a generated class extends instead of {@code PhDefault},
     * where {@code to-java.xsl} writes an {@code extends} clause of its own.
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
     * The directory with the tables of {@link MjInfer}, which
     * {@code purify.xsl} reads to find out which formations are safe to
     * cache.
     */
    private final Path inference;

    /**
     * The rows of those tables, indexed once and kept, since a version is
     * asked for every source file of the build and the tables of
     * {@code eo-runtime} are tens of megabytes.
     */
    private final Rows rows;

    /**
     * Whether every object becomes a class of its own, so the train is
     * {@link #CLASS_PER_OBJECT} and not {@link #XSLS}.
     */
    private final boolean apart;

    /**
     * Ctor for the train of {@link #XSLS}.
     *
     * @param diagnostics Which diagnostic artifacts to emit while transpiling
     * @param cvrg Whether located objects are wrapped into {@code PhCoverage}
     * @param base The class that a generated class extends instead of {@code PhDefault}
     * @param seconds How many seconds a single generated test may run
     * @param size How much memory a single generated test may allocate
     * @param measures Path to the file where XSL measurements are stored
     * @param dir The target directory of the build
     * @param tables The directory with the tables of {@link MjInfer}
     */
    Transpilation(
        final Tracking diagnostics,
        final boolean cvrg,
        final String base,
        final long seconds,
        final String size,
        final Path measures,
        final Path dir,
        final Path tables
    ) {
        this(diagnostics, cvrg, base, seconds, size, measures, dir, tables, false);
    }

    /**
     * Ctor.
     *
     * @param diagnostics Which diagnostic artifacts to emit while transpiling
     * @param cvrg Whether located objects are wrapped into {@code PhCoverage}
     * @param base The class that a generated class extends instead of {@code PhDefault}
     * @param seconds How many seconds a single generated test may run
     * @param size How much memory a single generated test may allocate
     * @param measures Path to the file where XSL measurements are stored
     * @param dir The target directory of the build
     * @param tables The directory with the tables of {@link MjInfer}
     * @param alone Whether every object becomes a class of its own
     */
    Transpilation(
        final Tracking diagnostics,
        final boolean cvrg,
        final String base,
        final long seconds,
        final String size,
        final Path measures,
        final Path dir,
        final Path tables,
        final boolean alone
    ) {
        this.tracking = diagnostics;
        this.coverage = cvrg;
        this.superclass = base;
        this.deadline = seconds;
        this.memory = size;
        this.measures = measures;
        this.target = dir;
        this.inference = tables;
        this.rows = new Rows(tables);
        this.apart = alone;
    }

    /**
     * Cache-key version segment: a fingerprint of the bundled transpile
     * XSLs and the libraries they {@code xsl:import}, plus the {@code trackLocations}/
     * {@code tracking}/{@code coverageTracking} flags, and whether the XMIR goes
     * into the Javadoc. The plugin version
     * is not part of it: {@link Caching} already folds that into the key of
     * every cache it makes. Folding the XSL content in means
     * that a change in the transformation logic invalidates the global
     * transpile cache even when the plugin version is unchanged (a
     * constant {@code -SNAPSHOT} during development), see #5578; folding
     * the imported libraries in too closes the gap where editing one of
     * them changed the actual output without changing anything in
     * {@link #XSLS} itself, see #6032. Folding the three flags, the name
     * of the base class, and the limits of a test in means changing any of
     * them also invalidates the cache, since all of them change what a build
     * of the same source produces: the first two, the base class, and the
     * limits change what {@code to-java.xsl} emits (see #6031, #5955, and
     * #9074), the XMIR flag decides whether every class opens with a Javadoc
     * holding the XMIR of its object (see #10359), and
     * {@code tracking} decides whether the XMIRs of the train are written
     * at all, which a cache hit would otherwise skip (see #7628).
     * The tables belong to {@link #version(Collection)} instead. The two
     * lists of sheets have different fingerprints, so a build with one of them
     * never takes the Java of the other.
     *
     * @return The version segment shared by every source
     */
    String version() {
        final String[] sheets;
        if (this.apart) {
            sheets = Transpilation.CLASS_PER_OBJECT;
        } else {
            sheets = Transpilation.XSLS;
        }
        return String.format(
            "%s-%b-%b-%b-%b-%s-%d-%s",
            new Fingerprint(
                Stream.concat(
                    Arrays.stream(sheets), Arrays.stream(Transpilation.IMPORTS)
                ).toArray(String[]::new)
            ).get(),
            this.tracking.locations(), this.tracking.steps(), this.tracking.xmir(),
            this.coverage, this.superclass,
            this.deadline, this.memory
        );
    }

    /**
     * Cache-key version segment for a file holding these objects.
     *
     * <p>{@code purify.xsl} reads the tables and stamps {@code @pure}, which
     * {@code to-java.xsl} turns into {@code new PhSticky(...)}, so a source
     * with different rows is different Java (#7627, #7945). The Java files
     * of that source are keyed by the same segment: {@code Transpiling}
     * derives the cache of one tojo from this and hands it to
     * {@code JavaFiles}, so a class never comes back from a slot the rows
     * of another build filled (#8001).</p>
     *
     * <p>{@link #CLASS_PER_OBJECT} has no {@code purify.xsl}, so there the
     * tables change nothing and nobody reads them.</p>
     *
     * @param locators The locators of the objects the file holds
     * @return The version segment for {@link CachePath}
     */
    String version(final Collection<String> locators) {
        final String version;
        if (this.apart) {
            version = this.version();
        } else {
            version = String.format("%s-%s", this.version(), this.rows.digest(locators));
        }
        return version;
    }

    /**
     * Whether every object becomes a class of its own.
     *
     * @return True if it does
     */
    boolean apart() {
        return this.apart;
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
        final Train<Shift> train;
        if (this.apart) {
            train = Transpilation.classes(this.deadline, this.memory);
        } else {
            train = this.train();
        }
        return this.transformation(train, name);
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

    private Train<Shift> train() {
        final boolean track = this.tracking.locations();
        final boolean xmir = this.tracking.xmir();
        final boolean instrument = this.coverage;
        final String base = this.superclass;
        final long seconds = this.deadline;
        final String size = this.memory;
        final Path tables = this.inference;
        return Transpilation.TRAINS.get().computeIfAbsent(
            String.format(
                "%b|%b|%b|%s|%d|%s|%s", track, xmir, instrument, base, seconds, size, tables
            ),
            ignored -> Transpilation.compiled(track, xmir, instrument, base, seconds, size, tables)
        );
    }

    private static Train<Shift> classes(final long seconds, final String size) {
        final int last = Transpilation.CLASS_PER_OBJECT.length - 1;
        return Transpilation.TRAINS.get().computeIfAbsent(
            String.format("classes|%d|%s", seconds, size),
            ignored -> new TrFull(
                new TrJoined<>(
                    new TrClasspath<>(
                        Arrays.copyOf(Transpilation.CLASS_PER_OBJECT, last)
                    ).back(),
                    new TrDefault<>(
                        new StClasspath(
                            Transpilation.CLASS_PER_OBJECT[last],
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

    private static Train<Shift> compiled(
        final boolean track, final boolean xmir, final boolean instrument, final String base,
        final long seconds, final String size, final Path tables
    ) {
        final int last = Transpilation.XSLS.length - 1;
        final int classes = Arrays.asList(Transpilation.XSLS).indexOf(Transpilation.CLASSES);
        return new TrFull(
            new TrJoined<>(
                new TrClasspath<>(
                    Arrays.copyOf(Transpilation.XSLS, classes)
                ).back(),
                new TrDefault<>(
                    new StClasspath(Transpilation.CLASSES, String.format("xmir %b", xmir))
                ),
                new TrClasspath<>(
                    Arrays.copyOfRange(Transpilation.XSLS, classes + 1, last - 1)
                ).back(),
                new TrDefault<>(
                    new StPure(Transpilation.XSLS[last - 1], tables),
                    new StClasspath(
                        Transpilation.XSLS[last],
                        String.format("disclaimer %s", new Disclaimer()),
                        String.format("trackLocations %b", track),
                        String.format("coverage %b", instrument),
                        String.format("phiDefaultClass %s", base),
                        String.format("deadline %d", seconds),
                        String.format("maxmem %s", size)
                    )
                )
            )
        );
    }
}
