/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.yegor256.Jaxec;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.cactoos.io.ResourceOf;
import org.cactoos.list.ListOf;
import org.cactoos.text.TextOf;
import org.cactoos.text.UncheckedText;
import org.eolang.xax.XtSticky;
import org.eolang.xax.XtYaml;
import org.eolang.xax.Xtory;

/**
 * One YAML file with an example for {@link Rendering}.
 *
 * <p>The file has EO sources, one entry, its protocol and either the
 * whole Java atom or an exact {@code fragment} of its source.
 * The tables of {@code eo:infer} are what the engine writes
 * for the sources, unless the keys {@code facts} and {@code answers}
 * hold them, see {@link Tables}. So the sources hold what the engine
 * needs to tell what the body gives, the atoms it calls and a caller
 * that hands its voids their data, besides the object of the entry.
 * When the file names no Java file, the entry must be a taint, and no
 * atom may be written. The key {@code helpers} lists other entries that are
 * rendered in the same run, each with its own locator, number, protocol
 * and, when its atom is a numeric one, the key {@code numeric}, since the
 * atoms of an object and of its child may call the methods of each other.
 * The key {@code choice} says that the atom only chooses one of two objects,
 * so that all readers of the body may share what it has chosen.</p>
 *
 * @since 0.64.0
 */
final class RenderPack {

    /**
     * The content of the YAML file.
     */
    private final Xtory story;

    /**
     * The temporary directory of the test.
     */
    private final Path temp;

    /**
     * Ctor.
     *
     * @param name The name of the YAML file, without its extension
     * @param home The temporary directory of the test
     */
    RenderPack(final String name, final Path home) {
        this(
            new XtSticky(
                new XtYaml(
                    new UncheckedText(
                        new TextOf(
                            new ResourceOf(
                                String.format("org/eolang/lowering/render-packs/%s.yaml", name)
                            )
                        )
                    ).asString()
                )
            ),
            home
        );
    }

    /**
     * Ctor.
     *
     * @param pack The content of the YAML file
     * @param home The temporary directory of the test
     */
    RenderPack(final Xtory pack, final Path home) {
        this.story = pack;
        this.temp = home;
    }

    /**
     * Every check of the YAML file that failed after the rendering.
     *
     * @return The checks that failed, or an empty list when all of them passed
     * @throws IOException If a file cannot be read or written
     */
    Collection<String> unmet() throws IOException {
        final Collection<String> failed = new ArrayList<>(0);
        for (final Object key : this.story.map().keySet()) {
            if (!Arrays.asList(
                "locator", "number", "eo", "voids", "stubs", "facts", "answers",
                "protocol", "file", "java", "fragment", "numeric", "choice", "helpers",
                "terse"
            ).contains(key)) {
                failed.add(String.format("unknown key: %s", key));
            }
        }
        final Path atoms = this.rendered();
        final String listed = Files.readString(
            this.temp.resolve("rendered.tsv"), StandardCharsets.UTF_8
        );
        final String row = String.format(
            "%s%s", RenderPack.row(this.story.map()),
            this.demands("helpers").stream()
                .map(helper -> RenderPack.row((Map<?, ?>) helper))
                .collect(Collectors.joining())
        );
        if (this.story.map().containsKey("file")) {
            failed.addAll(this.missing(atoms));
            if (!listed.equals(row)) {
                failed.add(String.format("rendered.tsv: %s, while %s", row, listed));
            }
        } else if (!RenderPack.files(atoms).isEmpty() || !listed.isEmpty()) {
            failed.add(String.format("no file, while %s and %s", RenderPack.files(atoms), listed));
        }
        return failed;
    }

    /**
     * Run the generated methods in a small Java fixture.
     *
     * @param fixture Name of the fixture
     * @return Lines printed by the program
     * @throws Exception If the program cannot be rendered or run
     */
    List<String> run(final String fixture) throws Exception {
        final String atom = Files.readString(
            this.rendered().resolve(this.story.map().get("file").toString())
        );
        final Path source = this.temp.resolve(String.format("%s.java", fixture));
        Files.writeString(
            source,
            new TextOf(
                new ResourceOf(String.format("org/eolang/lowering/%s.java.txt", fixture))
            ).asString().formatted(
                atom.substring(atom.indexOf("public Phi lambda()"), atom.lastIndexOf('}'))
            )
        );
        return new Jaxec("java", source.toString()).withTimeout(Duration.ofSeconds(30L))
            .exec().stdout().lines().collect(Collectors.toList());
    }

    private Collection<String> missing(final Path atoms) throws IOException {
        final Collection<String> failed = new ArrayList<>(0);
        final Path file = atoms.resolve(this.story.map().get("file").toString());
        if (Files.exists(file)) {
            final String java = Files.readString(file, StandardCharsets.UTF_8);
            final boolean matches;
            if (this.story.map().containsKey("fragment")) {
                matches = java.contains(this.story.map().get("fragment").toString());
            } else {
                matches = java.equals(this.story.map().get("java"));
            }
            if (!matches) {
                failed.add(String.format("java differs, the rendering wrote:%n%s", java));
            }
        } else {
            failed.add(String.format("file: %s, only %s", file, RenderPack.files(atoms)));
        }
        return failed;
    }

    private Path rendered() throws IOException {
        final String locator = this.story.map().get("locator").toString();
        final Path home = Files.createDirectories(this.temp);
        Files.write(
            home.resolve("entries.tsv"),
            String.format("%s\t%s%n%s", this.story.map().get("number"), locator, this.helpers())
                .getBytes(StandardCharsets.UTF_8)
        );
        for (final String table : new ListOf<>("voids", "stubs")) {
            Files.write(
                home.resolve(String.format("%s.tsv", table)),
                this.demands(table).stream()
                    .map(row -> String.format("%s%n", row))
                    .collect(Collectors.joining())
                    .getBytes(StandardCharsets.UTF_8)
            );
        }
        final Path sources = Files.createDirectories(
            this.temp.resolve("1-planting")
        );
        for (final Map.Entry<?, ?> source
            : ((Map<?, ?>) this.story.map().get("eo")).entrySet()) {
            Files.write(
                sources.resolve(source.getKey().toString().replace(".eo", ".xmir")),
                RenderPack.planted(
                    source.getKey().toString(), source.getValue().toString()
                ).getBytes(StandardCharsets.UTF_8)
            );
        }
        this.record(this.story.map());
        for (final Object helper : this.demands("helpers")) {
            this.record((Map<?, ?>) helper);
        }
        new Rendering(
            new Tables(this.temp, this.story.map()).value(),
            Boolean.TRUE.equals(this.story.map().get("terse"))
        ).exec(this.temp);
        return this.temp.resolve("6-atoms");
    }

    private void record(final Map<?, ?> entry) throws IOException {
        final Path protocol = this.temp.resolve("5-protocols")
            .resolve(new Locator(entry.get("locator").toString()).protocol());
        Files.createDirectories(protocol.getParent());
        Files.write(
            protocol, entry.get("protocol").toString().getBytes(StandardCharsets.UTF_8)
        );
    }

    private String helpers() {
        return this.demands("helpers").stream()
            .map(helper -> (Map<?, ?>) helper)
            .map(row -> String.format("%s\t%s%n", row.get("number"), row.get("locator")))
            .collect(Collectors.joining());
    }

    private static String row(final Map<?, ?> entry) {
        return String.format(
            "%s\t%s%s%n", entry.get("number"), entry.get("locator"),
            Stream.of("numeric", "choice")
                .filter(entry::containsKey)
                .map(marker -> String.format("\t%s", marker))
                .collect(Collectors.joining())
        );
    }

    private static List<Path> files(final Path atoms) throws IOException {
        final List<Path> files;
        if (Files.exists(atoms)) {
            try (Stream<Path> all = Files.walk(atoms)) {
                files = all.filter(Files::isRegularFile)
                    .map(atoms::relativize)
                    .collect(Collectors.toList());
            }
        } else {
            files = new ListOf<>();
        }
        return files;
    }

    private List<?> demands(final String key) {
        return (List<?>) this.story.map().getOrDefault(key, new ListOf<>());
    }

    private static String planted(final String name, final String text) throws IOException {
        final String xmir;
        if (name.endsWith(".xmir")) {
            xmir = text;
        } else {
            xmir = new FixtureSyntax(text).parsed().toString();
        }
        return xmir;
    }
}
