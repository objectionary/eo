/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.github.lombrozo.xnav.Filter;
import com.github.lombrozo.xnav.Xnav;
import com.jcabi.xml.XML;
import com.jcabi.xml.XMLDocument;
import java.io.IOException;
import java.nio.file.Path;
import java.util.Collection;
import org.xembly.Directives;
import org.xembly.Xembler;

/**
 * The top objects of a program, those that are in no other object.
 *
 * <p>The sheets see one file at a time, while the class {@code Q} knows the
 * objects of all files, and the class of a directory knows a few of them. So
 * this is one document with the top object of every file and with the directory
 * it is in, as {@code directories.xsl} expects it. It decides nothing about
 * them, and leaves their Java behind, because it is not needed there.</p>
 *
 * @since 0.77
 */
final class Tops {

    /**
     * The XMIR files that the train for one file made.
     */
    private final Collection<Path> files;

    /**
     * Ctor.
     *
     * @param xmirs The XMIR files that the train for one file made
     */
    Tops(final Collection<Path> xmirs) {
        this.files = xmirs;
    }

    /**
     * All of them in one document, in the order of the files.
     *
     * @return The document
     * @throws IOException If a file cannot be read
     */
    XML xml() throws IOException {
        final Directives all = new Directives().add("objects");
        for (final Path file : this.files) {
            final Xnav object = new Xnav(new XMLDocument(file).inner()).element("object");
            all.add("object");
            for (final String part : new String[]{"metas", "o"}) {
                object.elements(Filter.withName(part)).forEach(
                    found -> all.add(part).append(Directives.copyOf(found.node())).up()
                );
            }
            all.up();
        }
        return new XMLDocument(new Xembler(all).domQuietly());
    }
}
