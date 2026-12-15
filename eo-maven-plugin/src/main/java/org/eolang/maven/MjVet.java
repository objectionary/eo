/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.jcabi.log.Logger;
import io.github.sekator778.seqdir.Seqdir;
import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Collection;
import org.apache.maven.plugins.annotations.LifecyclePhase;
import org.apache.maven.plugins.annotations.Mojo;
import org.apache.maven.plugins.annotations.Parameter;

/**
 * Mojo that reads the tables of {@code infer} and warns of what in them a
 * later goal may get wrong, after the {@code infer} goal.
 *
 * <p>EO has no types, so a void that one caller gives a number and another
 * one gives a string is no mistake. Yet {@code lower} assumes that a void
 * holds the object most of its copies bind, unless the least object of the
 * void, the one every object bound there can be seen as, is bytes, a
 * string, a number or a tuple, and the atom it builds may be wrong for the
 * other callers (#10150). So every void that the copies bind to objects of
 * more than one kind, with no least object they all can be seen as, as
 * {@link Mixed} finds them, gets one warning in the log, and the EO code
 * that binds it can be fixed later.</p>
 *
 * <p>This is no verdict on the program, so by default nothing of it fails
 * the build. With {@link #rigid} set, the build fails once every warning is
 * in the log, if there is at least one. When {@code infer} wrote no tables,
 * there is nothing to vet, and the goal only says so.</p>
 *
 * @since 0.64.0
 * @todo #10167:90min Turn {@code vet.rigid} on in {@code eo-runtime/pom.xml},
 *  once {@code vet} warns of no void there. It still warns of 44 of them.
 *  Of those, 15 are inside {@code string.regex}, whose character sets,
 *  parser steps and match results share no object they all decorate, as
 *  its nodes share {@code vertex}, and four more are like them elsewhere,
 *  such as the readers of {@code input}. Another 23 take any object by design, such as the
 *  elements of {@code tuple} or the two branches of a {@code bool}. The
 *  last two are the fallbacks of {@code file.size}, handed over with a void
 *  open, and a void of {@code string.chained} that gets a string and a
 *  tuple.
 */
@Mojo(
    name = "vet",
    defaultPhase = LifecyclePhase.PROCESS_SOURCES,
    threadSafe = true
)
public final class MjVet extends MjSafe {

    /**
     * The directory with {@code facts.xml} and {@code answers.xml}, falling
     * back to the directory {@code Seqdir} numbers "inference" when unset.
     */
    @Parameter(alias = "vet.tables", property = "eo.vet.tables")
    private File tables;

    /**
     * Whether the build fails when at least one void is bound to more than
     * one kind of object.
     */
    @Parameter(
        alias = "vet.rigid",
        property = "eo.vet.rigid",
        defaultValue = "false"
    )
    private boolean rigid;

    /**
     * Ctor.
     */
    public MjVet() {
        // nothing
    }

    @Override
    void exec() throws IOException {
        final Path home;
        if (this.tables == null) {
            home = new Seqdir(this.target.toPath(), 2).dirs().find("inference")
                .orElse(this.target.toPath().resolve("inference"));
        } else {
            home = this.tables.toPath();
        }
        if (Files.exists(home.resolve("facts.xml")) && Files.exists(home.resolve("answers.xml"))) {
            final Collection<String> lines = new Mixed(home).lines();
            for (final String line : lines) {
                Logger.warn(this, "%s", line);
            }
            Logger.info(
                this,
                "The tables in %[file]s hold %d void(s) bound to more than one kind of object",
                home, lines.size()
            );
            if (this.rigid && !lines.isEmpty()) {
                throw new IllegalStateException(
                    String.format(
                        "%d void(s) in %s are bound to more than one kind of object, while eo.vet.rigid demands one kind for every void",
                        lines.size(), home
                    )
                );
            }
        } else {
            Logger.info(this, "There are no tables of eo:infer in %[file]s, nothing to vet", home);
        }
    }
}
