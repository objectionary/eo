/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.xml.XMLDocument;
import java.io.IOException;
import java.nio.file.Path;
import java.util.Collection;
import java.util.HashSet;
import java.util.regex.Pattern;

/**
 * Relative names shared by planting, patching and the Maven goal.
 * Only files with a common basename need their EO package as a prefix.
 *
 * @since 1.0
 */
public final class CopyNames {

    /**
     * Characters that cannot appear in a package segment.
     */
    private static final Pattern INVALID = Pattern.compile("^\\.|\\.$|[/\\\\:\\s]|\\.\\.");

    /**
     * Basenames appearing more than once.
     */
    private final Collection<Path> repeated;

    /**
     * Ctor.
     *
     * @param sources All standalone XMIR sources, including unpatched ones
     */
    public CopyNames(final Iterable<Path> sources) {
        this(CopyNames.duplicates(sources));
    }

    private CopyNames(final Collection<Path> names) {
        this.repeated = names;
    }

    /**
     * Name relative to either output directory, with portable TSV separators.
     *
     * @param source Original XMIR
     * @return Relative name
     * @throws IOException If the source cannot be read
     */
    public String of(final Path source) throws IOException {
        String name = source.getFileName().toString();
        if (this.repeated.contains(source.getFileName())) {
            for (final String pkg : new XMLDocument(source).xpath(
                "/object/metas/meta[head='package'][1]/part[1]/text()"
            )) {
                if (pkg.isEmpty() || CopyNames.INVALID.matcher(pkg).find()) {
                    throw new IllegalStateException(String.format("Invalid package '%s'", pkg));
                }
                name = String.format("%s/%s", pkg.replace('.', '/'), name);
            }
        }
        return name;
    }

    private static Collection<Path> duplicates(final Iterable<Path> sources) {
        final Collection<Path> names = new HashSet<>();
        final Collection<Path> seen = new HashSet<>();
        for (final Path source : sources) {
            if (!seen.add(source.getFileName())) {
                names.add(source.getFileName());
            }
        }
        return names;
    }
}
