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
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.cactoos.Proc;
import org.cactoos.iterable.Filtered;
import org.cactoos.iterable.Mapped;
import org.cactoos.list.ListOf;
import org.cactoos.text.Split;
import org.cactoos.text.TextOf;
import org.xembly.Directives;

/**
 * The stage that writes a Java atom for every entry that phino computed.
 *
 * <p>This is where all the work of the module pays off. Without this
 * stage, the body of an object is a graph of many small objects, which EO
 * builds and computes while the program runs. After this stage, the same
 * body is a few lines of Java, which compute the symbols that phino made
 * in the protocol. These lines are put into a Java class, which is an
 * atom. Later, {@link Patching} puts this atom into the EO object.</p>
 *
 * <p>The atoms of an earlier build are deleted before this one writes any,
 * the way {@link Morphing} deletes the protocols of an earlier build. The
 * Maven goal hands the directory to javac whole, so an atom whose entry is
 * now a taint, or whose object was renamed or deleted, would otherwise be
 * compiled again and again (#9267).</p>
 *
 * <p>The Java files are written into a numbered {@code atoms}, next to the
 * directory of protocols, so that a reader of the build can compare every
 * atom with the protocol it was made from. The Maven goal gives this
 * directory to javac as one more directory of sources. The file name of
 * every atom is exactly the class name that the transpiler will use when
 * it meets that atom, so javac finds it. The atoms are not written into
 * the directory of generated sources, because the transpiler deletes
 * every file there that it did not write itself.</p>
 *
 * <p>This stage reads the protocol, and not the result of phino. The
 * protocol already says which operations happened, in what order, and on
 * which symbols, and this is all that a Java method needs. To read the
 * result of phino, this module would have to parse a phi-expression, and
 * this module never does that. How a protocol becomes Java is decided
 * only by the stylesheet {@code rendering.xsl}, one protocol at a time.
 * This class only finds what the stylesheet needs to know about the
 * entry: its number, its locator, the top object it is inside, and the
 * package of that object. The stylesheet also reads {@code stubs.tsv},
 * which {@link Planting} writes: a symbol that the λ of a stub made is
 * turned into a call of the object the stub is about, with its inputs
 * wrapped back into their types, and that call dataizes the object,
 * whether it became an atom or stayed in EO. The entries of the objects
 * with stubs are rendered before all the others, each after the stubs it
 * fires, as {@link Ordered} puts them, and when the protocol of
 * such an object comes down to one expression of operations over the
 * inputs of the stub, the stylesheet gives that expression back, and every
 * later entry computes a symbol of that stub by it, with no object built.
 * Such an expression stays in use even when the atom of its own entry is
 * dropped later, because two entries ask for one class: it is made of the
 * protocol, which is right all the same. The list of rendered entries
 * keeps the order of the entries. Once all class names have been claimed,
 * a second pass links enclosing atoms to the primitive calculations of
 * their recursive children, where the protocol proves the call only
 * needs data and the child can reuse a value its caller computes. The
 * atom of the parent then offers that calculation as a static method, and
 * the atom of the child is rendered once more, to call this method instead
 * of holding the same arithmetic itself. A helper that has no name in EO is
 * offered not only to its parent, but to every atom inside the same named
 * object, since the formation right around the helper may have no atom.
 * Such an atom calls the static method of the helper when its own protocol
 * spells out the very same calculation.</p>
 *
 * <p>An entry that phino did not run has no protocol, so it is skipped.
 * When the stylesheet finds that an entry is a taint, this class only
 * writes into the log why, and the object stays in EO exactly as it was
 * written. Every skipped entry and every taint gets its own line in the
 * log, at the level INFO, so that a reader of the build sees why each
 * object was not turned into Java. At the end, this class writes the
 * list of the entries it turned into atoms into the file
 * {@code rendered.tsv}, so that {@link Patching} knows which objects to
 * change.</p>
 *
 * <p>The transpiler names the atom of an argument of another object after
 * the top object only, so two entries may ask for one class. Each of them
 * is a taint then, since javac would find only one of the two.</p>
 *
 * <p>The atom preserves the object around computed data. The protocol
 * can name an object applied to its {@code φ} or to a named byte input.
 * The renderer checks the source of a named input to confirm the object
 * dataizes to that input before rebuilding it. Copies keep their own
 * attributes. An entry stays in EO when the atom cannot rebuild the
 * result object.</p>
 *
 * <p>Every {@code T} of the copies is a copy of {@code throw} by now, see
 * {@link Pruning}. phino stops at the λ of {@code throw}, since nothing
 * answers it, and the protocol keeps the message that copy got. So when
 * the root of an entry is such a copy, the atom only throws that message,
 * through {@code ExFailure}, which is what {@code T} does in eo-runtime,
 * and {@code recovered} catches it the same way. A message phino could
 * not write as a string literal, like the one of {@code T (string b)}, is
 * an object, which the atom builds and dataizes into the reason it
 * throws, the way {@code PhTerminator} dataizes its own reason. An object
 * the protocol names through anything but a chain of objects of the world
 * is a taint, since this stage never parses a phi-expression.</p>
 *
 * <p>A fork is an {@code if} whose condition nobody worked out, such as
 * the check of {@code bytes.xor} that its operands have one length. phino
 * works out both sides of it first. When they are the same up to their
 * symbols, phino joins them into one symbol, and the atom assigns that
 * symbol inside an {@code if} on the condition. Otherwise the run splits
 * into two flows, one per side, and the record of the fork holds what
 * each of them did from there on, with the forks they meet nested inside
 * it the same way. The atom is the tree of these forks: an {@code if} for
 * every fork, with the statements only one side needs inside that side,
 * and a {@code return} or a {@code throw} at the end of every flow. A flow
 * whose side is a copy of {@code throw} ends in the throw of its message,
 * the way the root of a whole entry does, computing the message first
 * where the message is an object.</p>
 *
 * @since 0.64.0
 * @todo #9248:45min Recover the object around each branch of an
 *  {@code if} when the branches return different objects. Inference
 *  names the possible results of the whole body. Once phino names the
 *  object each root reduced to, read it from that branch of the protocol.
 */
final class Rendering implements Proc<Path> {

    /**
     * The directory with the tables of {@code eo:infer},
     * {@code facts.xml} and {@code answers.xml}, which say what the body of
     * an entry gives.
     */
    private final Path tables;

    /**
     * Whether every atom is rendered in the terse layout, not the wide one.
     */
    private final boolean terse;

    /**
     * Ctor.
     *
     * @param tbls The directory with the tables of {@code eo:infer}
     */
    Rendering(final Path tbls) {
        this(tbls, false);
    }

    /**
     * Ctor.
     *
     * @param tbls The directory with the tables of {@code eo:infer}
     * @param narrow Whether every atom is rendered in the terse layout
     */
    Rendering(final Path tbls, final boolean narrow) {
        this.tables = tbls;
        this.terse = narrow;
    }

    @Override
    public void exec(final Path home) throws IOException {
        this.render(home, Map.of());
    }

    /**
     * Render the atoms and describe the final outcome of each entry.
     *
     * @param home The lowering directory
     * @param elapsed Time spent obtaining protocols by entry locator
     * @return The entry counts and outcomes for the summary
     * @throws IOException If the rendering files cannot be read or written
     */
    Directives render(final Path home, final Map<String, Long> elapsed) throws IOException {
        final long start = System.currentTimeMillis();
        this.validate(home);
        final Path entries = home.resolve("entries.tsv");
        final Path protocols = new Seqdir(home, 1).dirs().find("protocols").orElseThrow(
            () -> new IllegalStateException(
                String.format(
                    "There are no protocols in '%s', while rendering needs the protocols the morphing writes",
                    home
                )
            )
        );
        final Map<String, Path> tops = new HashMap<>(0);
        for (final Path copy : new Copies(home)) {
            tops.put(new XMLDocument(copy).xpath("/object/o[1]/@loc").get(0), copy);
        }
        final XSL sheet = new XSLDocument(
            Rendering.class.getResource("/org/eolang/lowering/rendering.xsl"),
            "/org/eolang/lowering/rendering.xsl"
        ).with(new Hrefs())
            .with("terse", this.terse)
            .with("voids", home.resolve("voids.tsv").toUri().toString())
            .with("stubs", home.resolve("stubs.tsv").toUri().toString())
            .with("inference", this.tables.toUri().toString()).with(
                "sources",
                tops.entrySet().stream()
                    .map(entry -> String.format("%s\t%s", entry.getKey(), entry.getValue().toUri()))
                    .collect(Collectors.joining(System.lineSeparator()))
            );
        final Path atoms = new Seqdir(home, 1).dirs().once("atoms");
        Rendering.clean(atoms);
        final Map<String, String> rendered = new LinkedHashMap<>(0);
        final Map<String, Collection<String>> claims = new HashMap<>(0);
        final Map<String, Map.Entry<String, String>> tainted = new LinkedHashMap<>(0);
        final Collection<String> lines = Rendering.lines(entries);
        final Collection<String> folds = new ArrayList<>(0);
        final Map<String, XSL> sheets = new HashMap<>(0);
        final Map<String, Collection<String>> closures = new HashMap<>(0);
        for (final String row : new Ordered(home.resolve("stubs.tsv"), protocols, lines)) {
            final String[] cells = row.split("\t", -1);
            final Path protocol = protocols.resolve(new Locator(cells[1]).protocol());
            if (Files.exists(protocol)) {
                final String top = Rendering.top(tops, cells[1]);
                final XSL entry = sheet
                    .with("folds", String.join("", folds))
                    .with("number", cells[0])
                    .with("locator", cells[1])
                    .with("top", top)
                    .with("source", tops.get(top).toUri().toString());
                final XML out = entry.transform(new XMLDocument(protocol));
                if (out.nodes("/rendered/atom").isEmpty()) {
                    final Map.Entry<String, String> taint = Map.entry(
                        out.xpath("/rendered/taint/@reason").get(0),
                        out.xpath("/rendered/taint/text()").get(0)
                    );
                    tainted.put(cells[1], taint);
                    Logger.info(
                        this,
                        "The entry %s at %s gets no Java atom and stays in EO as written, because: %s",
                        cells[0], cells[1], taint.getValue()
                    );
                } else {
                    final String file = this.save(atoms, out, cells[0], cells[1]);
                    rendered.put(String.format("%s%n", row), Rendering.marker(out));
                    folds.addAll(Rendering.folds(out));
                    sheets.put(cells[1], entry);
                    closures.put(
                        cells[1], out.nodes("/rendered/closure").stream()
                            .map(XML::toString).collect(Collectors.toList())
                    );
                    claims.computeIfAbsent(file, key -> new ArrayList<>(1))
                        .add(String.format("%s%n", row));
                }
            } else {
                tainted.put(cells[1], this.missing(protocol, cells, elapsed.containsKey(cells[1])));
            }
        }
        this.unshared(atoms, claims, rendered.keySet(), tainted);
        Rendering.link(atoms, protocols, rendered, sheets, closures);
        Rendering.rows(home, lines, rendered);
        final Outcomes outcomes = new Outcomes(lines, rendered.keySet(), tainted, elapsed);
        outcomes.log(atoms, System.currentTimeMillis() - start);
        return outcomes.directives();
    }

    private String save(
        final Path atoms, final XML out, final String number, final String locator
    ) throws IOException {
        final String name = out.xpath("/rendered/atom/@file").get(0);
        final Path file = atoms.resolve(name);
        Files.createDirectories(file.getParent());
        Files.writeString(file, out.xpath("/rendered/atom/text()").get(0), StandardCharsets.UTF_8);
        Logger.debug(
            this,
            "Rendered the entry %s at %s into %[file]s (%[size]s), with voids read: %s, statements: %s, ifs: %s",
            number, locator, file, Files.size(file),
            out.xpath("/rendered/atom/@voids").get(0),
            out.xpath("/rendered/atom/@statements").get(0),
            out.xpath("/rendered/atom/@branches").get(0)
        );
        return name;
    }

    private Map.Entry<String, String> missing(
        final Path protocol, final String[] cells, final boolean ran
    ) {
        final String reason;
        final String message;
        if (ran) {
            reason = "missing";
            message = String.format("Phino produced no protocol at %s", protocol);
        } else {
            reason = "out-of-scope";
            message = "The entry is outside the configured lowering scope";
        }
        Logger.info(
            this,
            "The entry %s at %s gets no Java atom and stays in EO as written, because: %s",
            cells[0], cells[1], message
        );
        return Map.entry(reason, message);
    }

    private static String marker(final XML out) {
        return String.join(
            "",
            new Mapped<>(
                mark -> String.format("\t%s", mark),
                new Filtered<>(
                    mark -> !out.nodes(String.format("/rendered/atom/@%s", mark)).isEmpty(),
                    new ListOf<>("numeric", "choice")
                )
            )
        );
    }

    private static void rows(
        final Path home, final Collection<String> lines, final Map<String, String> rendered
    ) throws IOException {
        Files.write(
            home.resolve("rendered.tsv"),
            String.join(
                "",
                new Mapped<>(
                    line -> String.format("%s%s%n", line.stripTrailing(), rendered.get(line)),
                    new Filtered<>(
                        rendered::containsKey,
                        new Mapped<>(line -> String.format("%s%n", line), lines)
                    )
                )
            ).getBytes(StandardCharsets.UTF_8)
        );
    }

    private void validate(final Path home) {
        for (final String table : new ListOf<>("facts.xml", "answers.xml")) {
            if (!Files.exists(this.tables.resolve(table))) {
                throw new IllegalStateException(
                    String.format(
                        "There is no '%s' in '%s', while rendering needs the tables of eo:infer to say what a body gives",
                        table, this.tables
                    )
                );
            }
        }
        final Path entries = home.resolve("entries.tsv");
        if (!Files.exists(entries)) {
            throw new IllegalStateException(
                String.format(
                    "There is no '%s', while rendering needs the entries the planting writes",
                    entries
                )
            );
        }
    }

    private static void link(
        final Path atoms, final Path protocols, final Map<String, String> rendered,
        final Map<String, XSL> sheets, final Map<String, Collection<String>> closures
    ) throws IOException {
        final Map<String, Collection<String>> loans = new HashMap<>(0);
        final Collection<String> asked = new HashSet<>(0);
        for (final Map.Entry<String, String> row : rendered.entrySet()) {
            final String location = row.getKey().stripTrailing().split("\t", -1)[1];
            final Collection<String> offers = new ListOf<>(
                new Offers(location, rendered.keySet(), closures)
            );
            if (!offers.isEmpty()) {
                sheets.put(
                    location, sheets.get(location).with(
                        "closures", String.format(
                            "<closures>%s</closures>", String.join("", offers)
                        )
                    )
                );
                final XML out = Rendering.relinked(atoms, protocols, row, sheets.get(location));
                loans.put(
                    location, new ListOf<>(new Mapped<>(XML::toString, out.nodes("/rendered/lent")))
                );
                asked.addAll(out.xpath("/rendered/asked/@locator"));
            }
        }
        for (final Map.Entry<String, String> row : rendered.entrySet()) {
            final String location = row.getKey().stripTrailing().split("\t", -1)[1];
            final Collection<String> lent = loans.getOrDefault(
                location.substring(0, location.lastIndexOf('.')), new ListOf<>()
            );
            if (asked.contains(location)) {
                Rendering.relinked(
                    atoms, protocols, row, sheets.get(location).with("asked", "true")
                );
            } else if (!closures.get(location).isEmpty() && !lent.isEmpty()) {
                Rendering.relinked(
                    atoms, protocols, row, sheets.get(location).with(
                        "loans", String.format("<loans>%s</loans>", String.join("", lent))
                    )
                );
            }
        }
    }

    private static XML relinked(
        final Path atoms, final Path protocols, final Map.Entry<String, String> row,
        final XSL sheet
    ) throws IOException {
        final XML out = sheet.transform(
            new XMLDocument(
                protocols.resolve(
                    new Locator(row.getKey().stripTrailing().split("\t", -1)[1]).protocol()
                )
            )
        );
        if (!out.nodes("/rendered/atom").isEmpty()) {
            row.setValue(Rendering.marker(out));
            Files.writeString(
                atoms.resolve(out.xpath("/rendered/atom/@file").get(0)),
                out.xpath("/rendered/atom/text()").get(0), StandardCharsets.UTF_8
            );
        }
        return out;
    }

    private static void clean(final Path atoms) throws IOException {
        try (Stream<Path> inside = Files.walk(atoms)) {
            for (final Path stale : new ListOf<>(
                inside.filter(path -> !path.equals(atoms))
                    .sorted(Comparator.reverseOrder())
                    .iterator()
            )) {
                Files.delete(stale);
            }
        }
    }

    private void unshared(
        final Path atoms, final Map<String, Collection<String>> claims,
        final Collection<String> rendered, final Map<String, Map.Entry<String, String>> tainted
    ) throws IOException {
        for (final Map.Entry<String, Collection<String>> claim : claims.entrySet()) {
            if (claim.getValue().size() > 1) {
                rendered.removeAll(claim.getValue());
                Files.delete(atoms.resolve(claim.getKey()));
                for (final String row : claim.getValue()) {
                    tainted.put(
                        row.stripTrailing().split("\t", -1)[1],
                        Map.entry(
                            "collision",
                            String.format("Multiple entries ask for %s", claim.getKey())
                        )
                    );
                }
                Logger.info(
                    this,
                    "%d entries get no Java atom and stay in EO as written, because all of them ask for %s",
                    claim.getValue().size(), claim.getKey()
                );
            }
        }
    }

    private static Collection<String> folds(final XML out) {
        return new ListOf<>(new Mapped<>(XML::toString, out.nodes("/rendered/fold")));
    }

    private static Collection<String> lines(final Path table) {
        final Collection<String> lines;
        if (Files.exists(table)) {
            lines = new ListOf<>(
                new Filtered<>(
                    line -> !line.isEmpty(),
                    new Mapped<>(
                        line -> line.asString().replaceFirst("^([^\\t]*\\t[^\\t]*)\\t.*$", "$1"),
                        new Split(new TextOf(table), "\\R")
                    )
                )
            );
        } else {
            lines = new ListOf<>();
        }
        return lines;
    }

    private static String top(final Map<String, Path> tops, final String locator) {
        String found = "";
        for (final String loc : tops.keySet()) {
            if ((locator.equals(loc) || locator.startsWith(String.format("%s.", loc)))
                && loc.length() > found.length()) {
                found = loc;
            }
        }
        if (found.isEmpty()) {
            throw new IllegalStateException(
                String.format(
                    "The entry at %s is inside none of the copies, while its atom is named after the top object it lives in",
                    locator
                )
            );
        }
        return found;
    }
}
