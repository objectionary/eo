/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Random;
import org.eolang.cache.GcShared;
import org.eolang.cache.GlobalCache;
import org.eolang.cache.Saved;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link JavaFiles}.
 *
 * @since 0.74
 */
@ExtendWith(MktmpResolver.class)
final class JavaFilesTest {

    @Test
    void countsJavaFilesItWrites(@Mktmp final Path temp) throws IOException {
        final long seed = new Random().nextLong();
        final String name = String.format(
            "bär%d.Ωne%d", Math.abs(seed % 97), Math.abs(seed % 13)
        );
        new Naming(temp.getFileSystem(), name).exec();
        final Path xmir = temp.resolve("main.xmir");
        new Saved(
            String.format(
                "<object><class java-name='%s'><java>class Ω {}</java></class></object>", name
            ),
            xmir
        ).value();
        MatcherAssert.assertThat(
            String.format(
                "the Java files written are not as many as the classes in the XMIR, seed: %d",
                seed
            ),
            new JavaFiles(temp.resolve("generated")).total(
                true, xmir, "", new GlobalCache.GcFresh()
            ),
            Matchers.equalTo(1)
        );
    }

    @Test
    void removesJavaFilesNotGeneratedInCurrentRun(@Mktmp final Path temp) throws IOException {
        final Path generated = temp.resolve("generated");
        final Path first = temp.resolve("first.xmir");
        final Path second = temp.resolve("second.xmir");
        new Saved(
            "<object><class java-name='org.eolang.EOfirst'><java>class EOfirst {}</java></class></object>",
            first
        ).value();
        new Saved(
            "<object><class java-name='org.eolang.EOsecond'><java>class EOsecond {}</java></class></object>",
            second
        ).value();
        final JavaFiles initial = new JavaFiles(generated);
        initial.total(true, first, "", new GlobalCache.GcFresh());
        initial.total(true, second, "", new GlobalCache.GcFresh());
        initial.removeStale();
        final JavaFiles current = new JavaFiles(generated);
        current.total(true, second, "", new GlobalCache.GcFresh());
        current.removeStale();
        MatcherAssert.assertThat(
            "a stale Java file must be deleted while a currently-generated one must remain",
            Arrays.asList(
                generated.resolve("org/eolang/EOfirst.java").toFile().exists(),
                generated.resolve("org/eolang/EOsecond.java").toFile().exists()
            ),
            Matchers.equalTo(Arrays.asList(false, true))
        );
    }

    @Test
    void removesThePackageInfoOfAnOldBuild(@Mktmp final Path temp) throws IOException {
        final Path generated = temp.resolve("generated");
        final Path old = generated.resolve("org/eolang/package-info.java");
        new Saved("package org.eolang;", old).value();
        final Path xmir = temp.resolve("main.xmir");
        new Saved(
            "<object><class java-name='org.eolang.EOnew'><java>class EOnew {}</java></class></object>",
            xmir
        ).value();
        final JavaFiles files = new JavaFiles(generated);
        files.total(true, xmir, "", new GlobalCache.GcFresh());
        files.removeStale();
        MatcherAssert.assertThat(
            "a package-info.java is not generated any more, so the old one must go, but it stayed",
            old.toFile().exists(),
            Matchers.equalTo(false)
        );
    }

    @Test
    void keepsAJavaFileWrittenByAnotherToolInAnUntouchedDirectory(@Mktmp final Path temp)
        throws IOException {
        final Path generated = temp.resolve("generated");
        final Path foreign = generated.resolve("com/example/Foreign.java");
        new Saved("class Foreign {}", foreign).value();
        final Path xmir = temp.resolve("main.xmir");
        new Saved(
            "<object><class java-name='org.eolang.EOfirst'><java>class EOfirst {}</java></class></object>",
            xmir
        ).value();
        final JavaFiles files = new JavaFiles(generated);
        files.total(true, xmir, "", new GlobalCache.GcFresh());
        files.removeStale();
        MatcherAssert.assertThat(
            "a .java file written by another tool outside eo's own output directories must survive, but it didn't",
            foreign.toFile().exists(),
            Matchers.equalTo(true)
        );
    }

    @Test
    void takesTheJavaFileFromTheCacheTheGlobalCacheNames(@Mktmp final Path temp)
        throws IOException {
        final Path generated = temp.resolve("generated");
        final Path dir = temp.resolve("cache");
        new Saved(
            "class EOcached {}",
            dir.resolve("1.0-key").resolve("abcdef").resolve("EOmain.java")
        ).value();
        final Path xmir = temp.resolve("main.xmir");
        new Saved(
            "<object><class java-name='EOmain'><java>class EOmain {}</java></class></object>",
            xmir
        ).value();
        new JavaFiles(generated).total(
            false, xmir, "abcdef", new GcShared(dir, "1.0-key")
        );
        MatcherAssert.assertThat(
            "the Java file must come from the directory the global cache names",
            Files.readString(generated.resolve("EOmain.java")),
            Matchers.equalTo("class EOcached {}")
        );
    }

    @Test
    void missesTheJavaFileCachedUnderAnotherKey(@Mktmp final Path temp) throws IOException {
        final Path generated = temp.resolve("generated");
        final Path dir = temp.resolve("cache");
        new Saved(
            "class EOcached {}",
            dir.resolve("1.0-with-rows").resolve("abcdef").resolve("EOmain.java")
        ).value();
        final Path xmir = temp.resolve("main.xmir");
        new Saved(
            "<object><class java-name='EOmain'><java>class EOmain {}</java></class></object>",
            xmir
        ).value();
        new JavaFiles(generated).total(
            false, xmir, "abcdef", new GcShared(dir, "1.0-without-rows")
        );
        MatcherAssert.assertThat(
            "a Java file cached under another key must not be taken",
            Files.readString(generated.resolve("EOmain.java")),
            Matchers.equalTo("class EOmain {}")
        );
    }
}
