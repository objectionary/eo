/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.github.lombrozo.xnav.Filter;
import com.github.lombrozo.xnav.Xnav;
import com.jcabi.log.Logger;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collection;
import java.util.concurrent.ConcurrentHashMap;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.eolang.cache.Saved;

/**
 * The Java files that only tests of EO objects need.
 *
 * <p>These are the classes that JUnit runs, such as {@code TestEOnumber}, and
 * the classes of the objects inside the tests. {@code junit-class.xsl} marks
 * both with {@code for="tests"}. They live apart from {@link JavaFiles}, in the
 * sources of tests, otherwise they would get into the JAR.</p>
 *
 * @since 0.77
 */
final class JunitFiles {

    /**
     * The package that has all classes.
     */
    private static final String PACKAGE = "org/eolang";

    /**
     * How we call our files. Everything else in the same package belongs to
     * somebody else.
     */
    private static final Pattern OURS = Pattern.compile("(Test(Atom)?)?EO.*\\.java");

    /**
     * Directory with the generated sources of tests.
     */
    private final Path home;

    /**
     * Directories with the sources of tests, those that a person wrote too.
     */
    private final Path[] roots;

    /**
     * The files of this build, collected by many threads. {@link JavaFiles}
     * adds its files here too, because both may write into the same directory.
     */
    private final Collection<Path> fresh;

    /**
     * Ctor.
     *
     * @param home Directory with the generated sources of tests
     * @param roots Directories with the sources of tests, this one may be among them
     */
    JunitFiles(final Path home, final Path... roots) {
        this(home, ConcurrentHashMap.newKeySet(), roots);
    }

    /**
     * Ctor.
     *
     * @param home Directory with the generated sources of tests
     * @param fresh Where the files of this build are collected
     * @param roots Directories with the sources of tests, this one may be among them
     */
    JunitFiles(final Path home, final Collection<Path> fresh, final Path... roots) {
        this.home = home;
        this.fresh = fresh;
        this.roots = roots.clone();
    }

    /**
     * Save what the tests of an object need.
     *
     * <p>A file that is the same as before is left alone. Otherwise
     * {@code javac} would compile all tests again in every build.</p>
     *
     * @param xmir The XMIR of the object after all sheets
     * @throws IOException If fails to save
     */
    void save(final Path xmir) throws IOException {
        for (final Xnav clazz : new Xnav(xmir).element("object")
            .elements(Filter.withName("class"))
            .filter(each -> "tests".equals(each.attribute("for").text().orElse("")))
            .collect(Collectors.toList())) {
            final Path target = new Place(
                clazz.attribute("java-name").text().get()
            ).make(this.home, "java");
            final String java = clazz.element("java").text().get();
            if (this.handwritten(target)) {
                final String name = target.getFileName().toString().replace(".java", "");
                final String other = name.replaceFirst("Test", "TestAtom");
                this.save(
                    target.resolveSibling(String.format("%s.java", other)),
                    java.replace(name, other)
                );
            } else {
                this.save(target, java);
            }
        }
    }

    /**
     * Delete the files of previous builds that this one didn't make. Their
     * test, or the whole object, is gone or has another name now.
     *
     * @throws IOException If fails to delete
     */
    void removeStale() throws IOException {
        final Path dir = this.home.resolve(JunitFiles.PACKAGE);
        if (Files.exists(dir)) {
            try (Stream<Path> files = Files.list(dir)) {
                for (final Path file : files
                    .filter(each -> JunitFiles.OURS.matcher(each.getFileName().toString()).matches())
                    .filter(each -> !this.fresh.contains(each))
                    .collect(Collectors.toList())) {
                    Files.delete(file);
                    Logger.debug(this, "Deleted stale Java file of a test %[file]s", file);
                }
            }
        }
    }

    private void save(final Path target, final String java) throws IOException {
        if (!this.fresh.add(target)) {
            throw new IllegalStateException(
                String.format(
                    "Two objects have the same Java class '%s' for their tests, so one of the objects needs another name",
                    target.getFileName().toString().replace(".java", "")
                )
            );
        }
        if (!Files.exists(target) || !new Diff(Files.readString(target), java).same()) {
            new Saved(java, target).value();
        }
    }

    private boolean handwritten(final Path target) {
        return Arrays.stream(this.roots)
            .filter(
                root -> !root.toAbsolutePath().normalize()
                    .equals(this.home.toAbsolutePath().normalize())
            )
            .anyMatch(root -> Files.exists(root.resolve(this.home.relativize(target))));
    }
}
