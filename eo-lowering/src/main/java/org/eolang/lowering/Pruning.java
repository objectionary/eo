/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.log.Logger;
import com.jcabi.xml.XML;
import com.jcabi.xml.XMLDocument;
import com.jcabi.xml.XSL;
import com.jcabi.xml.XSLChain;
import com.jcabi.xml.XSLDocument;
import io.github.sekator778.seqdir.Seqdir;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Collection;
import java.util.HashSet;
import java.util.Map;
import java.util.TreeMap;
import java.util.TreeSet;
import org.cactoos.Proc;
import org.cactoos.iterable.Mapped;
import org.cactoos.iterable.Sorted;
import org.cactoos.list.ListOf;

/**
 * The stage that removes the tests from copies of all the sources, turns
 * every {@code T} there into a copy of {@code throw}, and tells phino
 * where every {@code if} stands.
 *
 * <p>In EO, a test is written inside the object it tests. But a test is
 * really a separate small program: it makes the objects it needs, runs
 * them, and checks the result. No other object uses what a test makes.
 * This module is interested only in the objects themselves. If the tests
 * stayed, phino would spend a lot of time on them, and it would learn
 * nothing useful from that work. In fact, this is what happened with
 * eo-runtime: phino got stuck on the tests of the very first objects.
 * So, the tests are removed before any other stage starts. The parser
 * marks every test with a special name, and this is how this stage finds
 * them.</p>
 *
 * <p>A {@code T} is an error of EO, like {@code T "oops"}, and the parser
 * writes it as the terminator of the calculus. phino stops at the
 * terminator, and nothing of the message is left in its protocol, so an
 * atom could never throw that message in Java. This is why every {@code T}
 * becomes a copy of {@code throw}, which {@link Planting} puts next to the
 * entries, and its argument becomes the {@code message} of that copy. phino
 * cannot answer the λ of {@code throw}, so it stops there, with the message
 * in its protocol, and {@link Rendering} writes an atom that throws it.
 * The stylesheet {@code pruning.xsl} cuts the tests, and the stylesheet
 * {@code throwing.xsl} turns every {@code T} into such a copy.</p>
 *
 * <p>A void nobody ever fills is an error of EO too, once it is read. When
 * the body of an object is another object with such a void, the stylesheet
 * {@code unsetting.xsl} puts a terminator into the void, and phino keeps
 * its message for the same reason.</p>
 *
 * <p>When phino can't work out the condition of an {@code if}, it fires
 * the fork of {@code bool} and works out both sides. All forks look the
 * same to phino, so a loop on an unknown condition, which runs one
 * {@code if} inside itself, is unrolled until phino runs out of time. This
 * is why the stylesheet {@code siting.xsl} gives every application of
 * {@code if} one more argument, {@code site🌵}, with bytes that name the
 * place of this {@code if}, and gives every fork of {@code true} and
 * {@code false} a void for it. phino then cuts a loop through one
 * {@code if}. An object of a user may have its own {@code if}, with no such
 * void, and an argument it doesn't have would give nothing. So, when an
 * object other than {@code bool} has an attribute {@code if}, no
 * {@code if} gets a site, and this stage warns about it.</p>
 *
 * <p>The original sources are never changed. For every source, this stage
 * writes a copy with no tests and no {@code T} into the directory
 * {@code 1-planting}, inside the home directory of the lowering, under the
 * same file name as the source. All the next stages read these copies. If
 * two sources have the same file name, they would need the same copy, and
 * one of them would be lost without any warning. So, in that case, this
 * stage fails the build. The copies of an earlier build are deleted first.
 * Without this, a source that was deleted from the project would still be
 * in the directory, and the next stages would still read it.</p>
 *
 * @since 0.64.0
 */
final class Pruning implements Proc<Path> {

    /**
     * The XMIR files of the build.
     */
    private final Collection<Path> sources;

    /**
     * Ctor.
     *
     * @param srcs The XMIR files of the build
     */
    Pruning(final Collection<Path> srcs) {
        this.sources = srcs;
    }

    @Override
    public void exec(final Path home) throws IOException {
        final XSL sheet = new XSLChain(
            new ListOf<>(
                new Mapped<XSL>(
                    name -> new XSLDocument(Pruning.class.getResource(name), name),
                    new ListOf<>(
                        "/org/eolang/lowering/pruning.xsl",
                        "/org/eolang/lowering/throwing.xsl",
                        "/org/eolang/lowering/unsetting.xsl"
                    )
                )
            )
        );
        final Collection<String> names = new HashSet<>(this.sources.size());
        final Path planting = new Seqdir(home, 1).dirs().once("planting");
        for (final Path stale : new Copies(home)) {
            Files.delete(stale);
        }
        final Map<String, XML> pruned = new TreeMap<>();
        for (final Path source : new Sorted<>(this.sources)) {
            if (!names.add(source.getFileName().toString())) {
                throw new IllegalStateException(
                    String.format(
                        "The source '%s' is named like another one of the build, while the pruning keeps one copy per name",
                        source
                    )
                );
            }
            pruned.put(
                source.getFileName().toString(),
                sheet.transform(new XMLDocument(source))
            );
        }
        final Collection<String> owners = new TreeSet<>();
        for (final XML xml : pruned.values()) {
            owners.addAll(xml.xpath("//o[@name='if']/parent::o/@loc"));
        }
        owners.remove("Φ.bool");
        if (!owners.isEmpty()) {
            Logger.warn(
                this,
                "No 'if' gets a site, since these objects besides 'bool' have an attribute 'if': %s",
                String.join(", ", owners)
            );
        }
        final XSL siting = new XSLDocument(
            Pruning.class.getResource("/org/eolang/lowering/siting.xsl"),
            "/org/eolang/lowering/siting.xsl"
        ).with("sited", String.valueOf(owners.isEmpty()));
        for (final Map.Entry<String, XML> entry : pruned.entrySet()) {
            Files.write(
                planting.resolve(entry.getKey()),
                siting.transform(entry.getValue()).toString()
                    .getBytes(StandardCharsets.UTF_8)
            );
        }
        Logger.info(
            this,
            "Cut the tests out of %d XMIR files, turned every T into a throw, and gave every if its site, into %[file]s",
            this.sources.size(),
            planting
        );
    }
}
