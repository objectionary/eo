/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.parser;

import com.github.lombrozo.xnav.Xnav;
import com.jcabi.matchers.XhtmlMatchers;
import com.jcabi.xml.StrictXML;
import com.jcabi.xml.XMLDocument;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.parallel.Isolated;
import org.xembly.Directives;
import org.xembly.Xembler;

/**
 * Test case for {@link DrProgram}.
 *
 * <p>Other parser tests capture the schema URI when they generate XMIR.
 * An override from this class would point them at its temporary file,
 * which may already be gone when they validate the document.</p>
 *
 * @since 0.49
 */
@Isolated
final class DrProgramTest {

    @Test
    void buildsProgramElement() throws Exception {
        MatcherAssert.assertThat(
            "XMIR program element is built",
            XhtmlMatchers.xhtml(
                new Xembler(new DrProgram()).xml()
            ),
            XhtmlMatchers.hasXPaths(
                "/object[@dob and @time and @version and @revision]"
            )
        );
    }

    @Test
    void setsSchemaLocation() throws Exception {
        MatcherAssert.assertThat(
            "XSD location is set",
            new Xnav(new XMLDocument(new Xembler(new DrProgram()).xml()).inner())
                .element("object").attribute("xsi:noNamespaceSchemaLocation").text().get(),
            Matchers.not(Matchers.emptyString())
        );
    }

    @Test
    void checksThatSchemaLocationPointToFile() throws Exception {
        MatcherAssert.assertThat(
            "URL of XSD is set to file",
            new Xnav(new XMLDocument(new Xembler(new DrProgram()).xml()).inner()).element("object")
                .attribute("xsi:noNamespaceSchemaLocation").text().get(),
            Matchers.startsWith("file:///")
        );
    }

    @Test
    void checksThatSchemaLocationPointToExistingFile() throws Exception {
        MatcherAssert.assertThat(
            "XSD file exists",
            Paths.get(
                new URI(
                    new Xnav(new XMLDocument(new Xembler(new DrProgram()).xml()).inner())
                        .element("object").attribute("xsi:noNamespaceSchemaLocation").text().get()
                )
            ).toFile().exists(),
            Matchers.is(true)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void doesNotDuplicateSlashesInSchemaLocation() throws Exception {
        MatcherAssert.assertThat(
            "URL of XSD has no redundant slash after the scheme",
            new Xnav(new XMLDocument(new Xembler(new DrProgram()).xml()).inner()).element("object")
                .attribute("xsi:noNamespaceSchemaLocation").text().get(),
            Matchers.not(Matchers.startsWith("file:////"))
        );
    }

    @Test
    void honorsExplicitXmirXsdProperty() throws Exception {
        final Path file = Files.createTempFile("xmir", ".xsd");
        try {
            Files.write(file, "<xsd/>".getBytes(StandardCharsets.UTF_8));
            MatcherAssert.assertThat(
                "explicit xmir.xsd property overrides the relative guesses",
                DrProgramTest.schemaWith(file.toString()),
                Matchers.equalTo(file.toUri().toString())
            );
        } finally {
            Files.delete(file);
        }
    }

    @Test
    void ignoresMissingXmirXsdProperty() throws Exception {
        final Path missing = Paths.get("does-not-exist-1234567890.xsd").toAbsolutePath();
        MatcherAssert.assertThat(
            "schema location falls back to a guess when the xmir.xsd property does not exist",
            DrProgramTest.schemaWith(missing.toString()),
            Matchers.not(Matchers.equalTo(missing.toUri().toString()))
        );
    }

    @Test
    void ignoresEmptyXmirXsdProperty() throws Exception {
        MatcherAssert.assertThat(
            "schema location falls back to a guess when the xmir.xsd property is empty",
            DrProgramTest.schemaWith(""),
            Matchers.not(Matchers.emptyString())
        );
    }

    @Test
    void validatesAgainstSchema() {
        Assertions.assertDoesNotThrow(
            new StrictXML(
                new XMLDocument(
                    new Xembler(
                        new Directives().append(new DrProgram())
                            .add("listing").set("hello, world!").up()
                            .add("o").attr("name", "bar")
                    ).domQuietly()
                )
            )::inner,
            "XMIR document validates correctly"
        );
    }

    private static String schemaWith(final String override) throws Exception {
        final String previous = System.setProperty("xmir.xsd", override);
        try {
            return new Xnav(new XMLDocument(new Xembler(new DrProgram()).xml()).inner())
                .element("object").attribute("xsi:noNamespaceSchemaLocation").text().get();
        } finally {
            if (previous == null) {
                System.clearProperty("xmir.xsd");
            } else {
                System.setProperty("xmir.xsd", previous);
            }
        }
    }
}
