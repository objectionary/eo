/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.yegor256.Jaxec;
import com.yegor256.Jhome;
import com.yegor256.Result;
import java.nio.file.Path;
import java.util.Optional;
import java.util.logging.Logger;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link Main}.
 *
 * @since 0.1
 */
final class MainTest {

    @Test
    void runsWithBigEnoughHeap() {
        final int gbs = 2;
        MatcherAssert.assertThat(
            String.format(
                "The maximum heap size is not big enough, some tests may fail, try to set JAVA_OPTS environment variable to '-Xmx%dg'",
                gbs
            ),
            Runtime.getRuntime().maxMemory(),
            Matchers.greaterThanOrEqualTo(1024L * 1024 * 1024 * gbs)
        );
    }

    @Test
    void printsVersion() {
        MatcherAssert.assertThat(
            "Prints its own version properly",
            MainTest.stderr("--version"),
            Matchers.allOf(
                Matchers.containsString("."),
                Matchers.not(Matchers.containsString(" "))
            )
        );
    }

    @Test
    void printsHelp() {
        MatcherAssert.assertThat(
            "Prints help summary properly",
            MainTest.stderr("--help"),
            Matchers.containsString("Usage: ")
        );
    }

    @Test
    void dropsTheUnreachableObjectNameFromTheHelp() {
        MatcherAssert.assertThat(
            "the help must not name an object the root cannot take, while it did",
            MainTest.stderr("--help"),
            Matchers.not(Matchers.containsString("org.eolang.io.stdio"))
        );
    }

    @Test
    void deliversCleanOutput() {
        MatcherAssert.assertThat(
            "Incorrect output when dataizing \"true\" object",
            MainTest.stderr("true"),
            Matchers.stringContainsInOrder(
                String.format("%n---%n"),
                "true",
                String.format("%n")
            )
        );
    }

    @Test
    void reportsOnlyEventsDuringDataization() {
        final Statistics stats = new StCounting();
        stats.allocated();
        stats.dispatched();
        final Phi app = new PhDefault() {
            @Override
            public byte[] delta() {
                stats.allocated();
                stats.dispatched();
                stats.dispatched();
                return new byte[] {1};
            }
        };
        for (int run = 0; run < 2; ++run) {
            MatcherAssert.assertThat(
                "Each dataization reports its own events",
                Main.result(app, Optional.of(stats)),
                Matchers.containsString("Object allocations: 1, dynamic dispatches: 2")
            );
        }
    }

    @Test
    void omitsStatisticsFromDefaultCliOutput() {
        MatcherAssert.assertThat(
            "The CLI omits counters until its runtime objects supply statistics",
            MainTest.stderr("true"),
            Matchers.not(Matchers.containsString("dynamic dispatches"))
        );
    }

    @Test
    void executesJvmFullRun() {
        MatcherAssert.assertThat(
            "Incorrect verbose output when dataizing \"false\" object",
            MainTest.stderr(Main.VERBOSE, "false"),
            Matchers.allOf(
                Matchers.containsString("EOLANG"),
                Matchers.containsString("false")
            )
        );
    }

    @Test
    void executesJvmFullRunWithDashedObject() {
        MatcherAssert.assertThat(
            "Fails with the proper error message",
            MainTest.stderr(Main.VERBOSE, "as-bytes"),
            Matchers.containsString("Couldn't find object 'Φ.as-bytes'")
        );
    }

    @Test
    void executesJvmFullRunWithAttributeCall() {
        MatcherAssert.assertThat(
            "Fails with the proper error message",
            MainTest.stderr(Main.VERBOSE, "string$as-bytes"),
            Matchers.containsString("Couldn't find object 'Φ.string$as-bytes'")
        );
    }

    @Test
    void executesJvmFullRunWithError() {
        MatcherAssert.assertThat(
            "Fails with the proper error message",
            MainTest.stderr(Main.VERBOSE, "stdout"),
            Matchers.containsString(
                "Error in \"Φ.stdout.φ.Δ\" "
            )
        );
    }

    @Test
    void printsDeepestErrorMessageOnlyOnce() {
        final String deepest = "out of i64 bounds";
        final String out = MainTest.stderr("nan.as-i64");
        MatcherAssert.assertThat(
            "The deepest error message must be printed once, not once per level of the cause chain",
            out.length() - out.replace(deepest, "").length(),
            Matchers.equalTo(deepest.length())
        );
    }

    @Test
    void executesWithObjectNotFoundException() {
        MatcherAssert.assertThat(
            "Fails with the proper error message",
            MainTest.stderr("unavailable-name"),
            Matchers.containsString("Couldn't find object 'Φ.unavailable-name'")
        );
    }

    @Test
    @Timeout(30L)
    void suggestsObjectsFromAJarWithSpaces(@TempDir final Path temp) throws Exception {
        final Path classes = Path.of(
            Main.class.getProtectionDomain().getCodeSource().getLocation().toURI()
        );
        final Path jar = temp.resolve("eo runtime.jar");
        new Jaxec(
            new Jhome().java().toString(), "--module", "jdk.jartool",
            "--create", "--file", jar.toString(), "-C", classes.toString(), "."
        ).exec();
        MatcherAssert.assertThat(
            "The CLI must suggest the five best names from the packaged runtime",
            MainTest.exec(
                System.getProperty("java.class.path").replace(classes.toString(), jar.toString()),
                "datazed"
            ).stderr(),
            Matchers.matchesPattern(
                "(?s).*Couldn't find object 'Φ.datazed'.*\\R\\RDid you mean\\?\\R  - dataized(?:\\R  - [^\\r\\n]+){4}\\R(?!  - ).*"
            )
        );
    }

    @Test
    void printsFullStacktraceIfVerboseIsEnabled() {
        MatcherAssert.assertThat(
            "Prints full stacktrace when verbose mode is enabled",
            MainTest.stderr("--verbose", "org.eolang.examples.app"),
            Matchers.allOf(
                Matchers.containsString("at org.eolang.PhPackage.loadPhi"),
                Matchers.containsString("at org.eolang.PhPackage.take"),
                Matchers.containsString("at org.eolang.Main.run")
            )
        );
    }

    @Test
    void configuresRuntimeLoggerOnlyOnce() throws Exception {
        Main.main("--version");
        Main.main("--version");
        MatcherAssert.assertThat(
            "Repeated Main.main calls must not add another EO log handler",
            Logger.getLogger("org.eolang").getHandlers().length,
            Matchers.equalTo(1)
        );
    }

    @Test
    void treatsOptionAfterObjectNameAsArgument() {
        MatcherAssert.assertThat(
            "A --verbose placed after the object name must be an argument, not the verbose option, so no stacktrace is printed",
            MainTest.stderr("org.eolang.examples.app", Main.VERBOSE),
            Matchers.not(Matchers.containsString("at org.eolang.Main.run"))
        );
    }

    @Test
    void reportsMissingObjectNameWithoutStacktrace() {
        MatcherAssert.assertThat(
            "A missing object name is reported with a Java stack trace, unlike an empty one",
            MainTest.stderr(),
            Matchers.not(Matchers.containsString("at org.eolang.Main.main"))
        );
    }

    @Test
    void refusesToRunWithUnknownOption() {
        MatcherAssert.assertThat(
            "An unknown option is ignored and the object is dataized anyway",
            MainTest.stderr("--verbos", "true"),
            Matchers.not(Matchers.containsString("Finished in"))
        );
    }

    private static String stderr(final String... cmds) {
        return MainTest.exec(System.getProperty("java.class.path"), cmds).stderr();
    }

    private static Result exec(final String classpath, final String... cmds) {
        return new Jaxec(
            new Jhome().java().toString(),
            "-Dfile.encoding=UTF-8",
            "-Dsun.stdout.encoding=UTF-8",
            "-Dsun.stderr.encoding=UTF-8",
            "-cp",
            classpath,
            Main.class.getCanonicalName()
        ).with(cmds).withCheck(false).exec();
    }
}
