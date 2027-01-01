/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.github.lombrozo.xnav.Filter;
import com.github.lombrozo.xnav.Xnav;
import com.jcabi.log.Logger;
import com.jcabi.xml.XML;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Collection;
import java.util.HashSet;
import java.util.Set;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.eolang.cache.Footprint;
import org.eolang.cache.GlobalCache;
import org.eolang.cache.Saved;

/**
 * The Java files that a transpiled XMIR is written out as.
 *
 * <p>One XMIR carries a class per object, and every one of them becomes
 * a Java file under the generated sources directory, taken from the
 * global cache when the tojo is at a released hash and put there when
 * it is not.</p>
 *
 * <p>The implementation of an atom is written by hand, so no Java file is
 * made of it. Its JUnit companion is not: the class of an atom carries its
 * own {@code <tests>}, and that body reaches {@link JavaPlaced} like any
 * other. A class with no {@code <java>} body is not counted among the
 * generated main sources, while the companion is still placed (#9390).</p>
 *
 * <p>When every object becomes a class of its own, a class says in {@code @for}
 * who needs it. Those with {@code for="tests"} are left to {@link JunitFiles},
 * and the rest have no companions.</p>
 *
 * @since 0.74
 */
final class JavaFiles {

    /**
     * Java extension.
     */
    private static final String JAVA = "java";

    /**
     * Generated sources directory.
     */
    private final Path generated;

    /**
     * Java files generated during the current transpilation.
     *
     * <p>The collection is shared by parallel {@link #total(boolean, Path,
     * String, boolean, GlobalCache)} calls. It is reconciled only after all XMIRs have
     * been processed.</p>
     */
    private final Collection<Path> fresh;

    /**
     * Where a class of the current run would have gone, written or not.
     *
     * <p>A class this run decided to skip, such as the implementation of an
     * atom, names a directory all the same, and a file an earlier run left
     * there is stale exactly as one beside a file we did write (#7763).</p>
     */
    private final Collection<Path> touched;

    /**
     * Configured test source roots.
     */
    private final Path[] roots;

    /**
     * Ctor.
     *
     * @param dir Generated sources directory
     * @param roots Configured test source roots
     */
    JavaFiles(final Path dir, final Path... roots) {
        this.generated = dir;
        this.roots = roots.clone();
        this.fresh = new ConcurrentLinkedQueue<>();
        this.touched = new ConcurrentLinkedQueue<>();
    }

    /**
     * Generate java files and count them.
     *
     * @param rewrite Rewrite .java files even if they exist
     * @param target Full target path to XMIR after transpilation optimizations
     * @param hsh Tojo hash
     * @param tests Whether to generate test sources for this tojo
     * @param cache The cache of this XMIR, keyed by the objects it holds
     * @return Amount of generated .java files
     * @throws IOException If fails to save files
     * @checkstyle ParameterNumberCheck (6 lines)
     */
    int total(
        final boolean rewrite,
        final Path target,
        final String hsh,
        final boolean tests,
        final GlobalCache cache
    ) throws IOException {
        final AtomicInteger saved = new AtomicInteger(0);
        if (Files.exists(target)) {
            final Xnav object = new Xnav(target).element("object");
            final Collection<Xnav> classes = object.elements(Filter.withName("class"))
                .filter(clazz -> !"tests".equals(JavaFiles.purpose(clazz)))
                .collect(Collectors.toList());
            for (final Xnav clazz : classes) {
                final String jname = clazz.attribute("java-name").text().get();
                final Path tgt = new Place(jname).make(this.generated, JavaFiles.JAVA);
                this.touched.add(tgt);
                if (clazz.element("java").text().isPresent()) {
                    this.fresh.add(tgt);
                }
                final Footprint java = new FpJavaGenerated(
                    clazz, new FileGenerationReport(saved, tgt, target)
                );
                final Footprint kept = new FpIfReleased(
                    hsh,
                    cache.kept(
                        this.generated.relativize(tgt),
                        () -> hsh,
                        new RewritePolicy(rewrite, tgt),
                        java
                    ),
                    java
                );
                if (JavaFiles.purpose(clazz).isEmpty()) {
                    new JavaPlaced(kept, tgt, this.generated, this.roots).exec(clazz, tests);
                } else {
                    kept.apply(Paths.get(""), tgt);
                }
            }
            Logger.debug(
                this,
                "Generated %d Java files from %[file]s",
                saved.get(), target
            );
        }
        return saved.get();
    }

    /**
     * Save the classes that no single file is the source of, {@code Q} and
     * the directories, and count those that were saved.
     *
     * <p>They are made in every run, so a class that is the same as before
     * is left alone. Otherwise {@code javac} would see a new {@code Q}
     * each time and compile the whole program again.</p>
     *
     * @param classes The XMIR with the classes
     * @return Amount of saved files
     * @throws IOException If fails to save files
     */
    int refresh(final XML classes) throws IOException {
        int saved = 0;
        for (final XML clazz : classes.nodes("/object/class")) {
            final Path target = new Place(clazz.xpath("@java-name").get(0)).make(
                this.generated, JavaFiles.JAVA
            );
            final String java = clazz.xpath("java/text()").get(0);
            this.touched.add(target);
            this.fresh.add(target);
            if (!Files.exists(target) || !new Diff(Files.readString(target), java).same()) {
                new Saved(java, target).value();
                saved += 1;
            }
        }
        return saved;
    }

    /**
     * Delete generated Java files absent from the current XMIR collection.
     *
     * <p>Only considers files inside a directory this run's own {@link
     * #fresh} output actually landed in, never the whole {@link #generated}
     * tree: {@code generated-sources} is the standard Maven convention
     * directory, and other generators (antlr4, protobuf, jaxb2, the
     * annotation-processor output of maven-compiler-plugin) can write their
     * own {@code .java} files there too, outside any directory eo itself
     * touched this run.</p>
     *
     * @throws IOException If fails to inspect or remove a generated file
     */
    void removeStale() throws IOException {
        if (Files.exists(this.generated)) {
            final Set<Path> expected = new HashSet<>(this.fresh);
            final Collection<Path> dirs = this.directories();
            try (Stream<Path> walk = Files.walk(this.generated)) {
                for (final Path file : walk.filter(Files::isRegularFile)
                    .filter(path -> path.toString().endsWith(JavaFiles.JAVA)).collect(
                        Collectors.toList()
                    )) {
                    if (dirs.contains(file.getParent())
                        && !expected.contains(file)
                        && !"package-info.java".equals(file.getFileName().toString())) {
                        Files.delete(file);
                        Logger.debug(this, "Deleted stale generated Java file %[file]s", file);
                    }
                }
            }
        }
    }

    /**
     * The directories this run's own output landed in, every parent up
     * to and including the generated sources root.
     *
     * <p>A class this run decided to skip names a directory all the
     * same, so the set covers what a transpile owns, and nothing another
     * generator wrote into the same convention directory.</p>
     *
     * @return The directories
     */
    Collection<Path> directories() {
        final Set<Path> dirs = new HashSet<>();
        for (final Path file : this.touched) {
            for (Path dir = file.getParent(); dir != null && dir.startsWith(this.generated);
                dir = dir.getParent()) {
                dirs.add(dir);
            }
        }
        return dirs;
    }

    private static String purpose(final Xnav clazz) {
        return clazz.attribute("for").text().orElse("");
    }
}
