/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.log.Logger;
import com.jcabi.xml.XML;
import com.jcabi.xml.XMLDocument;
import com.jcabi.xml.XSL;
import com.jcabi.xml.XSLDocument;
import io.github.sekator778.seqdir.Seqdir;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import org.cactoos.Proc;
import org.cactoos.iterable.Mapped;
import org.cactoos.iterable.Sorted;

/**
 * The stage that puts the atoms into the EO objects.
 *
 * <p>This is the last stage. It must come after {@link Rendering}, because
 * the body of an object may be taken away only when {@link Rendering}
 * really wrote a Java atom for it. An object whose entry is a taint, or
 * whose run was stopped because of the time limit, keeps its body, and
 * the transpiler compiles it as usual.</p>
 *
 * <p>This stage reads the original XMIR files with their tests. The file
 * {@code versions.xml} lists the copies and the calls that can use them.
 * Only entries listed in {@code rendered.tsv} have Java atoms, so a call
 * keeps its original target if its copy is missing from this list.
 * The change of one file is done by the stylesheet
 * {@code patching.xsl}. In an object whose entry was rendered, the
 * stylesheet replaces the body of the object, which is its {@code φ}
 * attribute, with an atom, so that the {@code φ} of the object is the atom
 * itself. All the other attributes of the object stay as they were. When
 * the transpiler meets this atom, it names its class after the object, with
 * {@code φ} at the end, which is exactly the class name that
 * {@link Rendering} gave to the Java file.</p>
 *
 * <p>A changed file is written into the directory of patched sources,
 * under the same relative name as its planted copy. A source where nothing changed is not
 * written at all. So a reader of the build finds in that directory only
 * what this module changed. The Maven goal then tells the transpiler to
 * read the patched copy instead of the source, but only where such a copy
 * exists. The copies are never deleted, so a copy from an earlier build
 * may still be in the directory, even when none of its objects can be an
 * atom any more. This is why this stage also writes the names of the
 * files it changed in this build into the file {@code patched.tsv}, next
 * to {@code rendered.tsv}. The Maven goal uses only the copies in that
 * list, and an old copy that is not in the list is ignored.</p>
 *
 * @since 0.64.0
 */
final class Patching implements Proc<Path> {

    /**
     * The XMIR files of the build.
     */
    private final Collection<Path> sources;

    /**
     * The types that go into the objects and come out of them, which are
     * shown in the log for every atom.
     */
    private final Signatures signatures;

    /**
     * Ctor.
     *
     * @param srcs The XMIR files of the build
     * @param tables The directory with the tables of {@code eo:infer}
     */
    Patching(final Collection<Path> srcs, final Path tables) {
        this(srcs, new Signatures(tables));
    }

    /**
     * Ctor.
     *
     * @param srcs The XMIR files of the build
     * @param types The types that go into the objects and come out of them
     */
    Patching(final Collection<Path> srcs, final Signatures types) {
        this.sources = srcs;
        this.signatures = types;
    }

    @Override
    public void exec(final Path home) throws IOException {
        final Path rendered = home.resolve("rendered.tsv");
        if (!Files.exists(rendered)) {
            throw new IllegalStateException(
                String.format(
                    "There is no '%s', while patching needs the entries the rendering wrote",
                    rendered
                )
            );
        }
        final Path patched = new Seqdir(home, 1).dirs().once("patched");
        final XSL sheet = new XSLDocument(
            Patching.class.getResource("/org/eolang/lowering/patching.xsl"),
            "/org/eolang/lowering/patching.xsl"
        ).with(new Hrefs())
            .with("rendered", rendered.toUri().toString());
        final Collection<String> files = new ArrayList<>(0);
        final CopyNames names = new CopyNames(this.sources);
        int atoms = 0;
        for (final Path source : new Sorted<>(this.sources)) {
            final XML out = sheet.transform(new XMLDocument(source));
            final List<String> locs = out.xpath(
                "//o[@name='φ'][o[@name='λ' and not(@atom)]]/../@loc"
            );
            if (!locs.isEmpty() || !out.nodes("//o[contains(@base, '.s🌵')]").isEmpty()) {
                final String name = names.of(source);
                final Path file = patched.resolve(name);
                Files.createDirectories(file.getParent());
                Files.write(file, out.toString().getBytes(StandardCharsets.UTF_8));
                files.add(String.format("%s%n", name));
                atoms += locs.size();
                Logger.info(
                    this, "Patched %[file]s: %s",
                    file, String.join(", ", new Mapped<>(this.signatures::of, locs))
                );
            }
        }
        Files.write(
            home.resolve("patched.tsv"),
            String.join("", files).getBytes(StandardCharsets.UTF_8)
        );
        Logger.info(
            this,
            "Put %d atom(s) into %d of %d XMIR files, patched into %[file]s",
            atoms, files.size(), this.sources.size(), patched
        );
    }
}
