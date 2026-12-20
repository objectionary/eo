/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.sun.net.httpserver.HttpServer;
import java.io.IOException;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.time.Duration;
import java.util.concurrent.atomic.AtomicInteger;
import org.cactoos.Func;
import org.cactoos.Input;
import org.cactoos.io.InputOf;
import org.cactoos.text.TextOf;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Tests for {@link OyRetried}.
 *
 * @since 0.64.0
 */
final class OyRetriedTest {

    @Test
    void triesTheProgramCheckAgainAfterAFailure() throws IOException {
        MatcherAssert.assertThat(
            "The program check was not tried again after a failure",
            new OyRetried(
                new Objectionary.Fake(
                    name -> new InputOf("[] > qux"), OyRetriedTest.answer(2), name -> false
                ),
                3,
                Duration.ZERO
            ).isProgram("org.eolang.qux"),
            Matchers.is(true)
        );
    }

    @Test
    void triesThePresenceCheckAgainAfterAFailure() throws IOException {
        MatcherAssert.assertThat(
            "The presence check was not tried again after a failure",
            new OyRetried(
                new Objectionary.Fake(
                    name -> new InputOf("[] > zed"), OyRetriedTest.answer(1), name -> false
                ),
                2,
                Duration.ZERO
            ).contains("org.eolang.zed"),
            Matchers.is(true)
        );
    }

    @Test
    void triesTheDirectoryCheckAgainAfterAFailure() throws IOException {
        MatcherAssert.assertThat(
            "The directory check was not tried again after a failure",
            new OyRetried(
                new Objectionary.Fake(
                    name -> new InputOf("[] > wux"), name -> false, OyRetriedTest.answer(3)
                ),
                4,
                Duration.ZERO
            ).isDirectory("org.eolang.wux"),
            Matchers.is(true)
        );
    }

    @Test
    void opensTheStreamAgainAfterAFailure() throws Exception {
        MatcherAssert.assertThat(
            "The stream of a program was not opened again after a failure",
            new TextOf(
                new OyRetried(
                    new Objectionary.Fake(name -> OyRetriedTest.program(4, "[] > jix")),
                    5,
                    Duration.ZERO
                ).get("org.eolang.jix")
            ).asString(),
            Matchers.equalTo("[] > jix")
        );
    }

    @Test
    void givesUpAfterTheLastAttempt() {
        Assertions.assertThrows(
            IOException.class,
            () -> new OyRetried(
                new Objectionary.Fake(name -> OyRetriedTest.program(3, "[] > vop")),
                3,
                Duration.ZERO
            ).get("org.eolang.vop").stream(),
            "The stream was opened beyond the number of attempts given"
        );
    }

    @Test
    void sendsEveryAttemptToTheServer() throws IOException {
        final AtomicInteger requests = new AtomicInteger();
        final HttpServer server = HttpServer.create(
            new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0
        );
        server.createContext(
            "/", exchange -> {
                if (requests.incrementAndGet() <= 2) {
                    exchange.sendResponseHeaders(503, -1L);
                } else {
                    exchange.sendResponseHeaders(200, -1L);
                }
                exchange.close();
            }
        );
        server.start();
        try {
            final UrlOy template = new UrlOy(
                String.format("http://127.0.0.1:%d/%%s/%%s", server.getAddress().getPort()),
                "kip"
            );
            MatcherAssert.assertThat(
                "The program was not found after the server failed twice",
                new OyRetried(
                    new OyRemote(template, template, Duration.ofSeconds(30L)),
                    3,
                    Duration.ZERO
                ).isProgram("org.eolang.kip"),
                Matchers.is(true)
            );
        } finally {
            server.stop(0);
        }
    }

    private static Func<String, Boolean> answer(final int failures) {
        final AtomicInteger calls = new AtomicInteger();
        return name -> {
            if (calls.incrementAndGet() <= failures) {
                throw new IOException(String.format("The server failed to check '%s'", name));
            }
            return true;
        };
    }

    private static Input program(final int failures, final String source) {
        final AtomicInteger calls = new AtomicInteger();
        return () -> {
            if (calls.incrementAndGet() <= failures) {
                throw new IOException(String.format("The server failed to send '%s'", source));
            }
            return new InputOf(source).stream();
        };
    }
}
