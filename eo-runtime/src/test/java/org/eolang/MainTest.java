/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.yegor256.Jaxec;
import com.yegor256.Jhome;
import java.util.logging.Logger;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;

/**
 * Test case for {@link Main}.
 *
 * @since 0.1
 */
final class MainTest {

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
    void printsResultAfterLine() {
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
    void printsResultAfterNameOfRuntimeWhenVerbose() {
        MatcherAssert.assertThat(
            "The name of the runtime or the result was not printed in the verbose mode",
            MainTest.stderr(Main.VERBOSE, "false"),
            Matchers.allOf(
                Matchers.containsString("EOLANG"),
                Matchers.containsString("false")
            )
        );
    }

    @Test
    void namesVoidThatNobodyFilled() {
        MatcherAssert.assertThat(
            "The failure did not name the attribute that is not set",
            MainTest.stderr("stdout"),
            Matchers.containsString("The attribute \"text\" of stdout is not set")
        );
    }

    @Test
    void printsFailureOfAttributeOnlyOnce() {
        final String reason = "out of i64 bounds";
        final String out = MainTest.stderr("nan.as-i64");
        MatcherAssert.assertThat(
            "The failure of the attribute of the object must be printed once, but it wasnt",
            out.length() - out.replace(reason, "").length(),
            Matchers.equalTo(reason.length())
        );
    }

    @Test
    void namesObjectThatDoesNotExist() {
        MatcherAssert.assertThat(
            "The failure did not name the object that nobody has",
            MainTest.stderr("unavailable-name"),
            Matchers.containsString("The object \"unavailable-name\" is not found in Q")
        );
    }

    @Test
    void printsFullStacktraceIfVerboseIsEnabled() {
        MatcherAssert.assertThat(
            "Prints full stacktrace when verbose mode is enabled",
            MainTest.stderr("--verbose", "org.eolang.examples.app"),
            Matchers.containsString("at org.eolang.Main.run")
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
        return new Jaxec(
            new Jhome().java().toString(),
            "-Dfile.encoding=UTF-8",
            "-Dsun.stdout.encoding=UTF-8",
            "-Dsun.stderr.encoding=UTF-8",
            "-cp",
            System.getProperty("java.class.path"),
            Main.class.getCanonicalName()
        ).with(cmds).withCheck(false).exec().stderr();
    }
}
