/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.xml.XML;
import java.io.IOException;
import org.cactoos.io.InputOf;
import org.eolang.parser.Canonical;
import org.eolang.parser.EoSyntax;

/**
 * EO source parsed by the lowering test fixtures.
 *
 * <p>Each source has its own parser, but they all reuse the same canonical
 * pipeline without package-specific objects, so the fixtures need not
 * compile the same stylesheets for every source.</p>
 *
 * @since 0.64.0
 */
final class FixtureSyntax {

    /**
     * Shared canonical pipeline.
     */
    private static final Canonical CANONICAL = new Canonical();

    /**
     * Source program.
     */
    private final String source;

    /**
     * Ctor.
     *
     * @param program Source program
     */
    FixtureSyntax(final String program) {
        this.source = program;
    }

    /**
     * Parse the fixture.
     *
     * @return Canonical XMIR document
     * @throws IOException If reading the source fails
     */
    XML parsed() throws IOException {
        return new EoSyntax(new InputOf(this.source), FixtureSyntax.CANONICAL).parsed();
    }
}
