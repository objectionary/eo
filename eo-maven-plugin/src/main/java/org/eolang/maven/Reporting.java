/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.jcabi.log.Logger;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;
import java.util.stream.Collectors;
import org.eolang.inference.Report;

/**
 * The pages a reader opens, one per source file of the program.
 *
 * <p>This one takes {@code answers.xml} as it finds it in the directory of
 * the tables and draws the author's own source with a mark on every object,
 * coloured by what the engine answers there. The pages land under
 * {@code target/site}, beside the coverage report, and not in
 * {@code target/eo/}, which is the compiler's scratch space. With no
 * {@code answers.xml}, or no prepared XMIR, nothing is drawn and nothing is
 * touched. Every page, and the index, ends with a footer that names the
 * version of the plugin and the time of the run, both given to the
 * constructor, so that a reader can tell a fresh report from one an older
 * build left behind.</p>
 *
 * <p>How many objects fall in each band is logged, and written down in
 * {@code ladder.txt} beside the directory of the tables as well, as a
 * {@link Ladder}: the log scrolls past, while the file is what a workflow
 * reads on the base and on the branch, to say on the pull request which way
 * the numbers moved.</p>
 *
 * @since 0.71.0
 */
final class Reporting implements Step {

    /**
     * The directory with the prepared XMIR files.
     */
    private final Path prepared;

    /**
     * The directory with the tables.
     */
    private final Path tables;

    /**
     * The directory for the pages.
     */
    private final Path pages;

    /**
     * The version of the plugin that draws the pages.
     */
    private final String version;

    /**
     * The time of the run, in ISO 8601 and in UTC.
     */
    private final String time;

    /**
     * Ctor.
     *
     * @param pre The directory with the prepared XMIR files
     * @param rows The directory with the tables
     * @param site The directory for the pages
     * @param release The version of the plugin that draws the pages
     * @param when The time of the run, in ISO 8601 and in UTC
     */
    Reporting(
        final Path pre, final Path rows, final Path site, final String release, final String when
    ) {
        this.prepared = pre;
        this.tables = rows;
        this.pages = site;
        this.version = release;
        this.time = when;
    }

    @Override
    public void exec() throws IOException {
        final Path answers = this.tables.resolve("answers.xml");
        if (Files.exists(answers) && Files.exists(this.prepared)) {
            final Map<String, Integer> tally = new Report(
                this.prepared, answers, this.version, this.time
            ).written(this.pages);
            final Path ladder = this.tables.resolveSibling("ladder.txt");
            Files.write(ladder, new Ladder(tally), StandardCharsets.UTF_8);
            Logger.info(
                this, "The inference report is in %[file]s, with %d object(s) by band: %s",
                this.pages,
                tally.values().stream().mapToInt(Integer::intValue).sum(),
                tally.entrySet().stream()
                    .map(band -> String.format("%s %d", band.getKey(), band.getValue()))
                    .collect(Collectors.joining(", "))
            );
            Logger.info(this, "The same numbers are written down in %[file]s", ladder);
        } else if (Files.exists(answers)) {
            Logger.info(
                this, "The directory %[file]s is absent, there is no inference report to draw",
                this.prepared
            );
        } else {
            Logger.info(
                this, "The file %[file]s is absent, there is no inference report to draw",
                answers
            );
        }
    }
}
