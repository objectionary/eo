/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.ArrayList;
import java.util.Collection;
import java.util.UUID;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.TestInfo;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.platform.engine.TestExecutionResult;
import org.junit.platform.engine.discovery.DiscoverySelectors;
import org.junit.platform.launcher.TestExecutionListener;
import org.junit.platform.launcher.TestIdentifier;
import org.junit.platform.launcher.core.LauncherDiscoveryRequestBuilder;
import org.junit.platform.launcher.core.LauncherFactory;

/**
 * Test case for {@link Maxmem}.
 *
 * @since 0.75.0
 */
final class MaxmemTest {

    @ParameterizedTest
    @CsvSource({
        "1G, 1073741824",
        "1g, 1073741824",
        "2GB, 2147483648",
        "512M, 536870912",
        "512m, 536870912",
        "65536K, 67108864",
        "'  4M  ', 4194304",
        "1024, 1024",
        "0, 0",
        "'', 0"
    })
    void readsLimitFromProperty(final String text, final long expected) {
        MatcherAssert.assertThat(
            String.format("Value '%s' of eo.maxmem must be read as bytes, but it wasnt", text),
            Maxmem.limit(text),
            Matchers.equalTo(expected)
        );
    }

    @Test
    void takesNoLimitFromAbsentProperty() {
        MatcherAssert.assertThat(
            "A property that is not set at all must mean no limit, but it didnt",
            Maxmem.limit(null),
            Matchers.equalTo(0L)
        );
    }

    @Test
    @Budget("3G")
    void takesLimitFromOwnBudget(final TestInfo info) {
        MatcherAssert.assertThat(
            "The budget written on a test was not taken as its limit",
            Maxmem.budget(info.getTestMethod().orElseThrow()),
            Matchers.equalTo(3L * 1024L * 1024L * 1024L)
        );
    }

    @Test
    void takesLimitFromPropertyWithoutBudget(final TestInfo info) {
        MatcherAssert.assertThat(
            "A test with no budget of its own did not get the limit of the property",
            Maxmem.budget(info.getTestMethod().orElseThrow()),
            Matchers.equalTo(Maxmem.limit(System.getProperty("eo.maxmem")))
        );
    }

    @Test
    void refusesToReadNonsense() {
        Assertions.assertThrows(
            IllegalArgumentException.class,
            () -> Maxmem.limit("plenty"),
            "A value that is not a size must be refused loudly, but it wasnt"
        );
    }

    @ParameterizedTest
    @CsvSource({
        "8589934592G",
        "17179869185G",
        "9223372036854775807K",
        "99999999999999999999"
    })
    void refusesSizeBeyondLong(final String text) {
        Assertions.assertThrows(
            IllegalArgumentException.class,
            () -> Maxmem.limit(text),
            String.format("Size '%s' beyond a long was wrapped around, not refused", text)
        );
    }

    @Test
    void waitsForThreadOfBodyThatOutlivedDeadline() {
        final Collection<String> left = new ArrayList<>(0);
        LauncherFactory.create().execute(
            LauncherDiscoveryRequestBuilder.request()
                .selectors(DiscoverySelectors.selectClass(MaxmemTest.Lazy.class))
                .build(),
            new TestExecutionListener() {
                @Override
                public void executionFinished(
                    final TestIdentifier test, final TestExecutionResult result
                ) {
                    Thread.getAllStackTraces().keySet().stream()
                        .map(Thread::getName)
                        .filter(MaxmemTest.Lazy.NAME::equals)
                        .forEach(left::add);
                }
            }
        );
        MatcherAssert.assertThat(
            "The thread of a test that was out of time was still there when the test was over",
            left,
            Matchers.empty()
        );
    }

    /**
     * A test that needs a while to stop, when its time is over.
     *
     * @since 0.78.0
     */
    static final class Lazy {

        /**
         * The name of the thread that runs the body.
         */
        private static final String NAME = UUID.randomUUID().toString();

        @Test
        @Timeout(value = 100, unit = TimeUnit.MILLISECONDS)
        @Budget("64G")
        @ExtendWith({Deadline.class, Maxmem.class})
        void stopsLater() throws InterruptedException {
            Thread.currentThread().setName(MaxmemTest.Lazy.NAME);
            try {
                new CountDownLatch(1).await();
            } catch (final InterruptedException ex) {
                final long end = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(300L);
                while (System.nanoTime() < end) {
                    Thread.onSpinWait();
                }
                throw ex;
            }
        }
    }
}
