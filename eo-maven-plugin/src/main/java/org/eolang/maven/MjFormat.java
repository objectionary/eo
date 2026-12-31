/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.github.lombrozo.xnav.Filter;
import com.github.lombrozo.xnav.Xnav;
import com.jcabi.log.Logger;
import com.jcabi.xml.XML;
import io.github.sekator778.seqdir.Seqdir;
import java.io.IOException;
import java.nio.file.Path;
import java.util.Collection;
import java.util.Map;
import java.util.Optional;
import java.util.stream.Collectors;
import org.apache.maven.plugins.annotations.LifecyclePhase;
import org.apache.maven.plugins.annotations.Mojo;
import org.apache.maven.plugins.annotations.Parameter;
import org.cactoos.io.InputOf;
import org.cactoos.text.UncheckedText;
import org.eolang.cache.GlobalCache;
import org.eolang.cache.Saved;
import org.eolang.parser.Canonical;
import org.eolang.parser.EoSyntax;
import org.eolang.parser.Utf8;
import org.eolang.printer.PenaltyKey;
import org.eolang.printer.Xmir;

/**
 * Enforce the canonical layout of {@code .eo} sources.
 *
 * <p>This goal walks through all registered {@code .eo} sources (see
 * {@link MjRegister}), reformats every one of them in memory by parsing
 * it to XMIR and printing it back with {@link Xmir#toEO()} until the text
 * stops changing (the moniker merge of #5739 is not a single-pass
 * fixpoint, so the canonical form is the fixpoint of parse-and-print), and
 * compares that against what is on disk. In its default "check" mode, it
 * prints a colored unified {@link Diff} for every file that diverges from
 * the canonical form and fails the build. When {@link #autofix} is turned
 * on (via the {@code eo.format.autofix} property), it overwrites the divergent
 * files with their canonical form instead of failing, much like
 * {@code gofmt -w} or {@code spotless:apply}.</p>
 *
 * <p>Parsing a source is by far the costliest thing this goal does, so it
 * does it as few times as it can: the sources are checked concurrently,
 * through {@link Threaded}, the way every other goal walks them, and each
 * settling pass keeps the tree it parsed instead of parsing the same text
 * again to lay it out.</p>
 *
 * <p>Every source is decoded strictly before {@link Raws} is asked for a tree,
 * so a file that is not UTF-8 fails with its own name and line instead of being
 * formatted from a tree the raw cache holds for an earlier text of the path.</p>
 *
 * @since 0.57.0
 */
@Mojo(
    name = "format",
    defaultPhase = LifecyclePhase.PROCESS_SOURCES,
    threadSafe = true
)
public final class MjFormat extends MjPenalties {

    /**
     * Overwrite divergent sources with their canonical form instead of
     * failing the build.
     */
    @Parameter(
        alias = "format.autofix",
        property = "eo.format.autofix",
        required = true,
        defaultValue = "false"
    )
    private boolean autofix;

    /**
     * Ctor.
     */
    public MjFormat() {
        // nothing
    }

    @Override
    void exec() throws IOException {
        final long start = System.currentTimeMillis();
        try (TjsForeign tojos = this.tojos()) {
            final Collection<TjForeign> sources = tojos.withSources();
            final Raws raws = new Raws(
                this.caching(Parsing.CACHE).with("raws"),
                new Seqdir(this.target.toPath(), 2).dirs().once("raw")
            );
            final GlobalCache canonicals = this.caching("canonical");
            final Path dir = new Seqdir(this.target.toPath(), 2).dirs().once("canonical");
            this.report(
                sources.size(),
                new Threaded<>(sources, tojo -> this.reformat(tojo, raws, canonicals, dir)).total(),
                System.currentTimeMillis() - start
            );
        }
    }

    private int reformat(
        final TjForeign tojo, final Raws raws, final GlobalCache canonicals, final Path dir
    ) throws IOException {
        final Path source = tojo.source();
        final String actual = new UncheckedText(
            new Utf8(new InputOf(source), source.toString())
        ).asString();
        final String canonical = this.canonical(tojo, raws, canonicals, dir);
        final Diff diff = new Diff(actual, canonical);
        final int diverged;
        if (diff.same()) {
            diverged = 0;
        } else {
            diverged = 1;
            if (this.autofix) {
                new Saved(canonical, source).value();
                Logger.info(this, "Reformatted %[file]s", source);
            } else {
                Logger.warn(
                    this,
                    "%[file]s is not formatted canonically:%n%s",
                    source,
                    diff.colored()
                );
            }
        }
        return diverged;
    }

    // The canonical form of the source, from the global cache when the
    // bytes of the source and the weights are the ones the cached form
    // was computed with, and computed again otherwise. The version of
    // the plugin, which is the version of the formatter, is already part
    // of the path the cache keeps its entries at, and
    // <code>eo.cache.bypass</code> leaves the cache out.
    private String canonical(
        final TjForeign tojo, final Raws raws, final GlobalCache canonicals, final Path dir
    ) throws IOException {
        final Path target = new Place(tojo.identifier()).make(dir, "eo");
        return new UncheckedText(
            new Utf8(
                new InputOf(
                    canonicals.footprint(
                        dir.relativize(target),
                        () -> String.format(
                            "%s;%s",
                            new TojoHash(tojo).get(),
                            MjFormat.spelled(this.weights())
                        ),
                        src -> this.computed(tojo, raws, src)
                    ).apply(tojo.source(), target)
                )
            )
        ).asString();
    }

    // The weights, spelled the way the key of a cache entry names them.
    private static String spelled(final Map<PenaltyKey, Integer> weights) {
        return weights.entrySet().stream()
            .map(entry -> String.format("%s=%d", entry.getKey(), entry.getValue()))
            .collect(Collectors.joining(";"));
    }

    // The canonical form the cache misses: what the source costs when it
    // is parsed and printed until the text stops changing.
    private String computed(
        final TjForeign tojo, final Raws raws, final Path src
    ) throws IOException {
        final String source = new UncheckedText(
            new Utf8(new InputOf(src), src.toString())
        ).asString();
        String structure = source;
        XML tree = MjFormat.checked(
            tojo.source(), structure, new Canonical().apply(raws.of(tojo))
        );
        Optional<String> settled = Optional.empty();
        final int settle = 8;
        for (int pass = 0; pass < settle; ++pass) {
            final String printed = new Xmir(tree).toEO();
            if (printed.equals(structure)) {
                settled = Optional.of(printed);
                break;
            }
            structure = printed;
            tree = MjFormat.checked(tojo.source(), structure, new EoSyntax(structure).parsed());
        }
        final String canon;
        if (settled.isPresent() && this.weights().isEmpty()) {
            canon = settled.get();
        } else {
            canon = new Xmir(tree, this.weights()).toEO();
        }
        return canon;
    }

    private static XML checked(final Path source, final String structure, final XML xmir) {
        final long errors = new Xnav(xmir.inner())
            .element("object")
            .element("errors")
            .elements(Filter.withName("error"))
            .filter(MjFormat::severe)
            .count();
        if (errors > 0L
            && (MjFormat.truncated(xmir, structure)
                || MjFormat.placeholder(xmir)
                || MjFormat.lossy(xmir))) {
            throw new IllegalStateException(
                String.format(
                    "%s does not fully parse (%d error(s) found) and part of it was lost, won't format it",
                    source, errors
                )
            );
        }
        return xmir;
    }

    private static boolean lossy(final XML xmir) {
        return new Xnav(xmir.inner())
            .path("//errors/error[@lossy]")
            .findAny()
            .isPresent();
    }

    private static boolean truncated(final XML xmir, final String structure) {
        final String[] lines = structure.split(String.valueOf('\n'), -1);
        int last = 0;
        for (int idx = 0; idx < lines.length; ++idx) {
            if (!lines[idx].isBlank()) {
                last = idx + 1;
            }
        }
        return new Xnav(xmir.inner())
            .path("//o[@line]")
            .mapToInt(node -> Integer.parseInt(node.attribute("line").text().orElse("0")))
            .max()
            .orElse(0) < last;
    }

    private static boolean placeholder(final XML xmir) {
        return new Xnav(xmir.inner())
            .path("//o")
            .anyMatch(MjFormat::empty);
    }

    private static boolean empty(final Xnav obj) {
        return !obj.attribute("base").text().isPresent()
            && !obj.attribute("name").text().isPresent()
            && obj.elements(Filter.all()).count() == 0L
            && obj.text().orElse("").isBlank();
    }

    private static boolean severe(final Xnav error) {
        final String severity = error.attribute("severity").text().orElse("");
        return "error".equals(severity) || "critical".equals(severity);
    }

    private void report(final int total, final int divergent, final long millis) {
        if (divergent == 0) {
            Logger.info(
                this,
                "All %d EO source(s) are formatted canonically, took %[ms]s to check",
                total, millis
            );
        } else if (this.autofix) {
            Logger.info(
                this,
                "Reformatted %d of %d EO source(s), took %[ms]s",
                divergent, total, millis
            );
        } else {
            throw new IllegalStateException(
                String.format(
                    "%d of %d EO source(s) are not formatted canonically; %s",
                    divergent,
                    total,
                    "run with -Deo.format.autofix to reformat them automatically"
                )
            );
        }
    }
}
