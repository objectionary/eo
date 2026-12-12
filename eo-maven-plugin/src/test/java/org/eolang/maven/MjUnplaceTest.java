/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import io.github.sekator778.seqdir.Seqdir;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.security.SecureRandom;
import java.util.List;
import java.util.Set;
import java.util.UUID;
import org.eolang.cache.Saved;
import org.eolang.maven.MjOptions.Filters;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link MjUnplace}.
 *
 * @since 0.1
 */
@ExtendWith(MktmpResolver.class)
final class MjUnplaceTest {

    @Test
    @SuppressWarnings("PMD.UnnecessaryLocalRule")
    void cleansAllTheFiles(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        final Path clazz = MjUnplaceTest.placed(temp, maven, "class");
        final Path text = MjUnplaceTest.placed(temp, maven, "txt");
        final Path bin = MjUnplaceTest.placed(temp, maven, "so");
        MatcherAssert.assertThat(
            "After executing UnplaceMojo, all the placed files must be removed",
            maven
                .execute(MjUnplace.class)
                .result(),
            Matchers.allOf(
                Matchers.not(Matchers.hasValue(clazz)),
                Matchers.not(Matchers.hasValue(text)),
                Matchers.not(Matchers.hasValue(bin))
            )
        );
    }

    @Test
    @SuppressWarnings("PMD.UnnecessaryLocalRule")
    void keepsClasses(@Mktmp final Path temp) throws IOException {
        final Filters filters = new Filters(Set.of(), Set.of(), Set.of("**/*.class"));
        final FakeMaven maven = new FakeMaven(temp).with("filters", filters);
        final Path clazz = MjUnplaceTest.placed(temp, maven, "class");
        final Path text = MjUnplaceTest.placed(clazz, maven, "txt");
        MatcherAssert.assertThat(
            "UnplaceMojo must keep .class files and remove .txt file",
            maven
                .execute(MjUnplace.class)
                .result(),
            Matchers.allOf(
                Matchers.hasValue(clazz),
                Matchers.not(Matchers.hasValue(text))
            )
        );
    }

    @Test
    @SuppressWarnings("PMD.UnnecessaryLocalRule")
    void updatesPlacedTojosFile(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        final Path file = MjUnplaceTest.placed(temp, maven, "bat");
        MatcherAssert.assertThat(
            "Tojo must be marked as unplaced",
            maven.execute(MjUnplace.class).placed().find(file).get().unplaced(),
            Matchers.is(true)
        );
    }

    @Test
    void deletesAllEmptyDirectories(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        MjUnplaceTest.placed(temp, maven, Paths.get("org/eolang/index.html"));
        MjUnplaceTest.placed(temp, maven, Paths.get("org/styles.css"));
        MatcherAssert.assertThat(
            "UnplaceMojo must delete all empty directories",
            maven.execute(MjUnplace.class).result(),
            Matchers.allOf(
                Matchers.not(Matchers.hasKey("target/classes/org/eolang")),
                Matchers.not(Matchers.hasKey("target/classes/org")),
                Matchers.hasKey("target/classes")
            )
        );
    }

    @Test
    void keepsBinaryThatPlaceDidNotCopy(@Mktmp final Path temp) throws IOException {
        final String binary = "org/eolang/f/x.class";
        final Path target = temp.resolve("target/classes").resolve(binary);
        new Saved("a class the project compiled itself", target).value();
        new Saved(
            "a class of the dependency",
            new Seqdir(temp.resolve("target"), 2).dirs().once("resolve").resolve(
                Paths.get(String.format("foo/hello/-/0.1/%s", binary))
            )
        ).value();
        final FakeMaven maven = new FakeMaven(temp).with("preserved", true);
        maven.execute(MjPlace.class);
        maven.execute(MjUnplace.class);
        MatcherAssert.assertThat(
            "The binary that place left alone must stay, but it was deleted",
            Files.exists(target),
            Matchers.is(true)
        );
    }

    @Test
    void preservesBinaryFiltersWhenConfigured() {
        final MjPlace mojo = new MjPlace();
        final Filters defaults = mojo.binaries();
        mojo.setPlaceBinaries(Set.of("*.class"));
        mojo.setSkipBinaries(Set.of("*.txt"));
        mojo.setKeepBinaries(Set.of("*.jar"));
        final Filters configured = mojo.binaries();
        mojo.setPlaceBinaries(Set.of("*.bin"));
        final Filters included = mojo.binaries();
        mojo.setSkipBinaries(Set.of("*.so"));
        MatcherAssert.assertThat(
            "Each binary parameter must preserve the other filters",
            List.of(defaults, configured, included, mojo.binaries()),
            Matchers.contains(
                new Filters(Set.of("**"), Set.of(), Set.of()),
                new Filters(Set.of("*.class"), Set.of("*.txt"), Set.of("*.jar")),
                new Filters(Set.of("*.bin"), Set.of("*.txt"), Set.of("*.jar")),
                new Filters(Set.of("*.bin"), Set.of("*.so"), Set.of("*.jar"))
            )
        );
    }

    private static Path placed(
        final Path temp, final FakeMaven maven, final String ext
    ) throws IOException {
        return MjUnplaceTest.placed(
            temp,
            maven,
            Paths.get(
                String.format("a/b/c/%d_foo.%s", new SecureRandom().nextInt(), ext)
            )
        );
    }

    private static Path placed(
        final Path temp, final FakeMaven maven, final Path relative
    ) throws IOException {
        final Path file = new Saved(
            UUID.randomUUID().toString(),
            maven.classesPath().resolve(relative)
        ).value();
        maven.placed().placeClass(
            file,
            temp.relativize(file).toString(),
            "eo-lib"
        );
        return file;
    }
}
