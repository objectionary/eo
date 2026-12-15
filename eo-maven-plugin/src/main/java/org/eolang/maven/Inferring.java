/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.jcabi.log.Logger;
import com.jcabi.xml.XML;
import com.jcabi.xml.XMLDocument;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Collection;
import java.util.Collections;
import java.util.Map;
import java.util.function.UnaryOperator;
import org.cactoos.iterable.Filtered;
import org.cactoos.iterable.Sorted;
import org.eolang.inference.Answers;
import org.eolang.inference.Decorated;
import org.eolang.inference.Decoratees;
import org.eolang.inference.Facts;
import org.eolang.inference.Names;
import org.eolang.inference.Prepared;
import org.eolang.inference.Walk;

/**
 * Read what a program says about its own objects and write it down.
 *
 * <p>The facts of a whole program are read at once, because an object in
 * one file is used by objects in others and no single file can be read on
 * its own. The XMIR files are named by the caller, prepared and left in the
 * second directory, while {@code facts.xml} goes to the third.
 * {@link MjInfer} names them from the registered tojos, and not from
 * whatever the parse directory still holds: a source that was deleted
 * leaves its XMIR behind, and reading that XMIR would put the facts of an
 * object nobody wrote any more into the document (#9271).</p>
 *
 * <p>Every object is named by the locator the parser gives it,
 * {@code Φ.app.inc.φ.ρ}, which is unique across the whole program and needs
 * no dictionary to be read. It also makes the facts of many files one
 * document, since no two files can name the same locator.</p>
 *
 * <p>Each file is made ready by {@link Prepared} before {@link Facts} reads
 * it: every chain of names is split into one object per name, and the
 * locators are set again on the objects the split made. That is what the
 * prepared files hold, and they are worth keeping, since every row of
 * {@code facts.xml} points into them.</p>
 *
 * <p>The engine then reads {@code facts.xml} alone and writes
 * {@code answers.xml} beside it: for every place, which objects it can be
 * when Java runs the program. It knows a few names of the program, the
 * {@link Names}, and nothing else of it.</p>
 *
 * <p>When the answers leave a void bound to kinds that share no object,
 * {@link Decoratees} makes up one for them and writes it down in
 * {@code decoratees.xml} beside the other two tables (#10228). The program
 * is then not what the answers describe any more: every such kind
 * decorates a new object. So the files are prepared again into the
 * directory {@code decorated} beside the tables, with the kinds decorated
 * by {@link Decorated} and the new objects among them, and the facts and
 * the answers are written once more, over the first ones. The prepared
 * files of the program stay as they were, and no later goal compiles the
 * new objects: they exist only for the answers, which name them as the
 * least objects of those voids.</p>
 *
 * @since 0.67.0
 */
final class Inferring implements Step {

    /**
     * The XMIR files the facts are read from.
     */
    private final Iterable<Path> sources;

    /**
     * The directory the XMIR files come from, which says where under
     * {@link #prepared} each of them lands.
     */
    private final Path input;

    /**
     * The directory for the prepared XMIR files, which keep the names they
     * had. It is emptied first, because {@link Facts} reads it back as the whole
     * program: a file left there by an earlier run would put the facts of a
     * deleted source into the document.
     */
    private final Path prepared;

    /**
     * The directory for {@code facts.xml} and {@code answers.xml}.
     */
    private final Path tables;

    /**
     * The names of the program the engine has to know.
     */
    private final Names names;

    /**
     * The locators of the top-level objects the program wrote itself, the
     * only ones whose kinds may decorate a made-up object.
     */
    private final Collection<String> owned;

    /**
     * Ctor, for a program that owns none of its objects.
     *
     * @param xmirs The XMIR files the facts are read from
     * @param parsed The directory those files come from
     * @param pre The directory for the prepared XMIR files
     * @param rows The directory for {@code facts.xml} and {@code answers.xml}
     * @param known The names of the program the engine has to know
     */
    Inferring(
        final Iterable<Path> xmirs, final Path parsed, final Path pre, final Path rows,
        final Names known
    ) {
        this(xmirs, parsed, pre, rows, known, Collections.emptyList());
    }

    /**
     * Ctor.
     *
     * @param xmirs The XMIR files the facts are read from
     * @param parsed The directory those files come from
     * @param pre The directory for the prepared XMIR files
     * @param rows The directory for {@code facts.xml} and {@code answers.xml}
     * @param known The names of the program the engine has to know
     * @param own The locators of the top-level objects the program wrote
     * @checkstyle ParameterNumberCheck (5 lines)
     */
    Inferring(
        final Iterable<Path> xmirs, final Path parsed, final Path pre, final Path rows,
        final Names known, final Collection<String> own
    ) {
        this.sources = xmirs;
        this.input = parsed;
        this.prepared = pre;
        this.tables = rows;
        this.names = known;
        this.owned = own;
    }

    @Override
    public void exec() throws IOException {
        if (Files.exists(this.input)) {
            this.inferred(this.prepared, UnaryOperator.identity(), Collections.emptyMap());
            new Deleted(this.tables.resolve("decorated").toFile()).get();
            final Path made = this.tables.resolve("decoratees.xml");
            final int count = new Decoratees(this.tables, this.owned).write(made);
            if (count > 0) {
                Logger.info(
                    this,
                    "Made up %d object(s) for kinds that share none, they are in %[file]s",
                    count, made
                );
                final Decorated decorated = new Decorated(made);
                this.inferred(this.tables.resolve("decorated"), decorated, decorated.objects());
            }
        } else {
            Logger.info(
                this, "The directory %[file]s is absent, nothing to infer from it",
                this.input
            );
        }
    }

    private void inferred(
        final Path home, final UnaryOperator<XML> before, final Map<String, XML> more
    ) throws IOException {
        new Deleted(home.toFile()).get();
        if (Files.exists(home)) {
            throw new IOException(
                Logger.format(
                    "Can't clean up %[file]s: prepared XMIRs of an earlier run are still there, and inferring them together with the current ones would describe sources that no longer exist",
                    home
                )
            );
        }
        Files.createDirectories(home);
        this.ready(home, before);
        for (final Map.Entry<String, XML> object : more.entrySet()) {
            Files.write(
                home.resolve(
                    String.format("%s.xmir", object.getKey().substring("Φ.".length()))
                ),
                new Prepared().apply(object.getValue()).toString()
                    .getBytes(StandardCharsets.UTF_8)
            );
        }
        new Facts().follow(home, this.tables);
        final long start = System.currentTimeMillis();
        new Answers(new Walk(this.tables.resolve("facts.xml"), this.names))
            .write(this.tables.resolve("answers.xml"));
        Logger.info(
            this,
            "The facts and the answers of the program are in %[file]s (%s), the answers took %[ms]s",
            this.tables, new Tabled(this.tables).asString(),
            System.currentTimeMillis() - start
        );
    }

    private void ready(final Path home, final UnaryOperator<XML> before) throws IOException {
        final Prepared train = new Prepared();
        for (final Path source : new Sorted<>(
            new Filtered<>(
                path -> path.toString().endsWith(".xmir") && Files.isRegularFile(path),
                this.sources
            )
        )) {
            final Path target = home.resolve(this.input.relativize(source));
            Files.createDirectories(target.getParent());
            Files.write(
                target,
                train.apply(before.apply(new XMLDocument(source))).toString()
                    .getBytes(StandardCharsets.UTF_8)
            );
        }
    }
}
