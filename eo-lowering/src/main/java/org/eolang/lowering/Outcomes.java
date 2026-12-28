/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.log.Logger;
import java.nio.file.Path;
import java.util.Collection;
import java.util.Map;
import org.cactoos.iterable.Mapped;
import org.cactoos.list.ListOf;
import org.xembly.Directives;

/**
 * Final rendering outcomes in entry-table order.
 *
 * @since 0.64.0
 */
final class Outcomes {

    /**
     * Entry-table rows.
     */
    private final Collection<String> lines;

    /**
     * Rows rendered as Java atoms.
     */
    private final Collection<String> atoms;

    /**
     * Reason codes and diagnostics by locator.
     */
    private final Map<String, Map.Entry<String, String>> taints;

    /**
     * Milliseconds spent obtaining each protocol by locator.
     */
    private final Map<String, Long> elapsed;

    /**
     * Ctor.
     *
     * @param rows The entry-table rows in order
     * @param rendered The rows rendered as Java atoms
     * @param tainted The reason codes and diagnostics by locator
     * @param timings The milliseconds spent obtaining each protocol
     */
    Outcomes(
        final Collection<String> rows, final Collection<String> rendered,
        final Map<String, Map.Entry<String, String>> tainted, final Map<String, Long> timings
    ) {
        this.lines = rows;
        this.atoms = rendered;
        this.taints = tainted;
        this.elapsed = timings;
    }

    /**
     * The counts and per-entry results for the summary.
     *
     * @return The summary fragment
     */
    Directives directives() {
        final Directives report = new Directives().add("entries")
            .attr("total", this.lines.size()).attr("atoms", this.atoms.size())
            .attr("taints", this.taints.size()).up();
        for (final String row : this.lines) {
            final String[] cells = row.split("\t", -1);
            report.add("entry").attr("number", cells[0]).attr("loc", cells[1])
                .attr("msec", this.elapsed.getOrDefault(cells[1], 0L));
            if (this.taints.containsKey(cells[1])) {
                final Map.Entry<String, String> reason = this.taints.get(cells[1]);
                report.attr("status", "taint").attr("reason", reason.getKey())
                    .set(reason.getValue());
            } else {
                report.attr("status", "atom");
            }
            report.up();
        }
        return report;
    }

    /**
     * Log the outcome counts.
     *
     * @param target The directory of rendered atoms
     * @param msec Elapsed rendering time
     */
    void log(final Path target, final long msec) {
        if (this.taints.isEmpty()) {
            Logger.info(
                Rendering.class,
                "Rendered %d atoms into %[file]s in %[ms]s, while no entries were taints",
                this.atoms.size(), target, msec
            );
        } else {
            Logger.info(
                Rendering.class,
                "Rendered %d atoms into %[file]s in %[ms]s, while %d entries were taints: %s",
                this.atoms.size(), target, msec, this.taints.size(),
                new Shortlist(
                    new ListOf<>(
                        new Mapped<>(loc -> loc.replaceFirst("^Φ\\.", ""), this.taints.keySet())
                    ),
                    6
                ).asString()
            );
        }
    }
}
