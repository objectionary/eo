/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.sun.net.httpserver.HttpServer;
import com.yegor256.WeAreOnline;
import java.io.ByteArrayInputStream;
import java.io.FilterInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.net.HttpURLConnection;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.MalformedURLException;
import java.net.URL;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.Arrays;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import org.cactoos.text.TextOf;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.api.function.ThrowingSupplier;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

/**
 * Test for {@link OyRemote}.
 *
 * @since 0.1.0
 */
final class OyRemoteTest {

    @ParameterizedTest
    @CsvSource({
        "0,false,1", "1,false,1", "2,false,1", "0,true,30", "1,true,30", "2,true,30"
    })
    void boundsRequestsWaitingForHeaders(final int operation, final boolean responds,
        final long seconds) throws Exception {
        final CountDownLatch arrived = new CountDownLatch(1);
        final HttpServer server = HttpServer.create(
            new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0
        );
        server.setExecutor(
            command -> {
                final Thread thread = new Thread(command);
                thread.setDaemon(true);
                thread.start();
            }
        );
        server.createContext(
            "/", exchange -> {
                arrived.countDown();
                if (responds) {
                    final byte[] body = "[] > foo".getBytes(StandardCharsets.UTF_8);
                    exchange.sendResponseHeaders(200, body.length);
                    exchange.getResponseBody().write(body);
                    exchange.close();
                }
            }
        );
        server.start();
        try {
            final UrlOy template = new UrlOy(
                String.format("http://127.0.0.1:%d/%%s/%%s", server.getAddress().getPort()), "stub"
            );
            final OyRemote remote = new OyRemote(template, template, Duration.ofSeconds(seconds));
            final ThrowingSupplier<Boolean> request = () -> switch (operation) {
                case 0 -> remote.isProgram("foo");
                case 1 -> remote.isDirectory("foo");
                default -> "[] > foo".equals(new TextOf(remote.get("foo")).asString());
            };
            Assertions.assertTimeoutPreemptively(
                Duration.ofSeconds(90),
                () -> {
                    if (responds) {
                        Assertions.assertTrue(request.get(), "The immediate response must succeed");
                    } else {
                        for (int attempt = 0; attempt < 5 && arrived.getCount() > 0L; ++attempt) {
                            Assertions.assertThrows(
                                IOException.class, request::get,
                                "Withheld headers must end in an IOException"
                            );
                            arrived.await(5L, TimeUnit.SECONDS);
                        }
                        MatcherAssert.assertThat(
                            "The server must receive the request before failure",
                            arrived.getCount(), Matchers.is(0L)
                        );
                    }
                },
                "Remote calls must finish even when the server withholds headers"
            );
        } finally {
            server.stop(0);
        }
    }

    @ParameterizedTest
    @CsvSource(value = {"s3cret,Bearer s3cret", "NULL,NULL"}, nullValues = "NULL")
    void sendsTheTokenToTheServer(final String token, final String expected)
        throws Exception {
        final AtomicReference<String> seen = new AtomicReference<>();
        final HttpServer server = HttpServer.create(
            new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0
        );
        server.createContext(
            "/", exchange -> {
                seen.set(exchange.getRequestHeaders().getFirst("Authorization"));
                final byte[] body = "[] > foo".getBytes(StandardCharsets.UTF_8);
                exchange.sendResponseHeaders(200, body.length);
                exchange.getResponseBody().write(body);
                exchange.close();
            }
        );
        server.start();
        try {
            final UrlOy template = new UrlOy(
                String.format(
                    "http://127.0.0.1:%d/%%s/%%s", server.getAddress().getPort()
                ),
                "stub"
            );
            new OyRemote(template, template, Duration.ofSeconds(5), token)
                .isDirectory("foo");
            MatcherAssert.assertThat(
                "The token must reach the server, or GitHub counts the request as anonymous",
                seen.get(), Matchers.is(expected)
            );
        } finally {
            server.stop(0);
        }
    }

    @Test
    void buildsCorrectUrlForProgram() throws Exception {
        MatcherAssert.assertThat(
            "UrlOy generates correct URL for program",
            new UrlOy(
                "https://raw/objectionary/home/%s/objects/%s.eo",
                "abcde"
            ).value("org.eolang.io.stdout"),
            Matchers.is(
                new URL("https://raw/objectionary/home/abcde/objects/io/stdout.eo")
            )
        );
    }

    @Test
    void buildsCorrectUrlForDirectory() throws Exception {
        MatcherAssert.assertThat(
            "UrlOy generates correct URL for directory",
            new UrlOy(
                "https://api/repos/objectionary/home/contents/objects/%2$s?ref=%1$s",
                "abcde"
            ).value("org.eolang.ss"),
            Matchers.is(
                new URL("https://api/repos/objectionary/home/contents/objects/ss?ref=abcde")
            )
        );
    }

    @Test
    void looksForDirectoryWhereAProgramMayRead() {
        MatcherAssert.assertThat(
            "The directory must be looked for in the API, not in the web page a person reads",
            new OyRemote(new ChRemote("master")).toString(),
            Matchers.containsString("Directory template: https://api.github.com/")
        );
    }

    @Test
    void throwsExceptionOnInvalidUrlForProgram() {
        Assertions.assertThrows(
            MalformedURLException.class,
            () -> new UrlOy(
                "hts:raw.githubusercontent.com/objectionary/home/%s/objects/%s.eo",
                "xyz"
            ).value("org.eolang.app"),
            "Expected MalformedURLException when the URL format is invalid"
        );
    }

    @Test
    void throwsExceptionOnInvalidUrlForDirectory() {
        Assertions.assertThrows(
            MalformedURLException.class,
            () -> new UrlOy(
                "hts:github.com/objectionary/home/tree/%s/objects/%s",
                "xyz"
            ).value("org.eolang.dir"),
            "Expected MalformedURLException when the URL format is invalid"
        );
    }

    @Test
    @ExtendWith(WeAreOnline.class)
    void checksPresenceOfProgram() throws IOException {
        MatcherAssert.assertThat(
            "OyRemote positively checks the presence of the program in Objectionary",
            new OyRetried(new OyRemote(new ChRemote("master"))).contains("stdout"),
            Matchers.is(true)
        );
    }

    @Test
    @ExtendWith(WeAreOnline.class)
    void checksPresenceOfDirectory() throws IOException {
        MatcherAssert.assertThat(
            "OyRemote positively checks the presence of the directory in Objectionary",
            new OyRetried(new OyRemote(new ChRemote("master"))).isDirectory("number"),
            Matchers.is(true)
        );
    }

    @Test
    @ExtendWith(WeAreOnline.class)
    void checksPresenceOfProgramWithNarrowHash() throws IOException {
        final String stdout = "stdout";
        MatcherAssert.assertThat(
            String.format(
                "OyRemote with narrow hash should have contained program %s, but it didn't",
                stdout
            ),
            new OyRetried(
                new OyRemote(
                    new ChNarrow(
                        new ChRemote("master")
                    )
                )
            ).contains(stdout),
            Matchers.is(true)
        );
    }

    @Test
    void doesNotReturnThrottledResponseBodyAsSource() throws Exception {
        final HttpServer server = HttpServer.create(
            new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0
        );
        server.createContext(
            "/",
            exchange -> {
                final byte[] body = "429: Too Many Requests".getBytes(StandardCharsets.UTF_8);
                exchange.sendResponseHeaders(429, body.length);
                exchange.getResponseBody().write(body);
                exchange.close();
            }
        );
        server.start();
        try {
            final String tpl = String.format(
                "http://127.0.0.1:%d/%%s/%%s.eo", server.getAddress().getPort()
            );
            Assertions.assertThrows(
                IOException.class,
                () -> new OyRemote(
                    new UrlOy(tpl, "stub"),
                    new UrlOy(tpl, "stub")
                ).get("org.eolang.foo").stream(),
                "Expected an IOException instead of the throttled HTTP body being returned as EO source"
            );
        } finally {
            server.stop(0);
        }
    }

    @Test
    void reportsNameInTheEoObjectSlotWhenObjectNotFound() throws Exception {
        MatcherAssert.assertThat(
            "The object name must show up in the 'EO object' slot of the message",
            OyRemoteTest.message(404),
            Matchers.containsString("EO object 'org.eolang.txt.sprintf'")
        );
    }

    @Test
    void reportsUrlInTheByUrlSlotWhenObjectNotFound() throws Exception {
        MatcherAssert.assertThat(
            "The URL must show up in the 'by url' slot of the message",
            OyRemoteTest.message(404),
            Matchers.containsString("by url: http://127.0.0.1")
        );
    }

    @Test
    void doesNotBlameTheNameWhenTheServerFails() throws Exception {
        MatcherAssert.assertThat(
            "A server error must be reported as a failed download, not as a misspelled name",
            OyRemoteTest.message(503),
            Matchers.both(
                Matchers.containsString("HTTP error 503")
            ).and(
                Matchers.not(Matchers.containsString("misspelled"))
            )
        );
    }

    @Test
    @ExtendWith(WeAreOnline.class)
    void checksPresenceOfDirectoryWithNarrowHash() throws IOException {
        final String directory = "tuple";
        MatcherAssert.assertThat(
            String.format(
                "OyRemote with narrow hash should have contained directory %s, but it didn't",
                directory
            ),
            new OyRetried(
                new OyRemote(
                    new ChNarrow(
                        new ChRemote("master")
                    )
                )
            ).isDirectory(directory),
            Matchers.is(true)
        );
    }

    @Test
    void releasesBodyOfNotFoundResponse() throws Exception {
        MatcherAssert.assertThat(
            "The body of a 404 response must be released, while it stays open",
            OyRemoteTest.released(404),
            Matchers.is(true)
        );
    }

    @Test
    void releasesBodyOfThrottledResponse() throws Exception {
        MatcherAssert.assertThat(
            "The body of a 429 response must be released, while it stays open",
            OyRemoteTest.released(429),
            Matchers.is(true)
        );
    }

    @ParameterizedTest
    @CsvSource({
        "200, false", "200, true",
        "404, false", "404, true",
        "500, false", "500, true",
        "503, false", "503, true",
        "599, false", "599, true",
        "600, false", "600, true"
    })
    void doesNotMemoizeServerErrors(final int code, final boolean directory) throws Exception {
        final AtomicInteger status = new AtomicInteger(code);
        final AtomicInteger requests = new AtomicInteger();
        final HttpServer server = HttpServer.create(
            new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0
        );
        server.createContext(
            "/", exchange -> {
                requests.incrementAndGet();
                final byte[] body = "presence".getBytes(StandardCharsets.UTF_8);
                exchange.sendResponseHeaders(status.get(), body.length);
                exchange.getResponseBody().write(body);
                exchange.close();
            }
        );
        server.start();
        try {
            final String template = String.format(
                "http://127.0.0.1:%d/%%s/%%s", server.getAddress().getPort()
            );
            final OyRemote remote = new OyRemote(
                new UrlOy(template, "stub"), new UrlOy(template, "stub")
            );
            final OyCached cached = new OyCached(remote);
            boolean refused = false;
            boolean first = false;
            try {
                first = OyRemoteTest.presence(cached, directory);
            } catch (final IOException error) {
                refused = true;
            }
            final int before = requests.get();
            status.set(200);
            final boolean recovered = OyRemoteTest.presence(cached, directory);
            final int after = requests.get();
            final boolean direct = OyRemoteTest.presence(remote, directory);
            final boolean temporary = code >= 500 && code < 600;
            MatcherAssert.assertThat(
                "Temporary server errors must not be cached as missing; ordinary checks stay cached",
                Arrays.asList(refused, first, recovered, after > before, direct),
                Matchers.equalTo(
                    Arrays.asList(
                        temporary, !temporary && code == 200,
                        temporary || code == 200, temporary, true
                    )
                )
            );
        } finally {
            server.stop(0);
        }
    }

    @Test
    void refusesToReadRefusalAsAbsenceOfDirectory() throws Exception {
        final HttpServer server = HttpServer.create(
            new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0
        );
        server.createContext(
            "/",
            exchange -> {
                exchange.sendResponseHeaders(HttpURLConnection.HTTP_FORBIDDEN, -1L);
                exchange.close();
            }
        );
        server.start();
        try {
            final String tpl = String.format(
                "http://127.0.0.1:%d/%%s/%%s", server.getAddress().getPort()
            );
            Assertions.assertThrows(
                IOException.class,
                () -> new OyRemote(
                    new UrlOy(tpl, "stub"),
                    new UrlOy(tpl, "stub")
                ).isDirectory("number"),
                "Expected an IOException instead of a refusal to serve standing for the directory being absent"
            );
        } finally {
            server.stop(0);
        }
    }

    private static boolean released(final int status) throws Exception {
        final AtomicBoolean closed = new AtomicBoolean(false);
        final HttpServer server = OyRemoteTest.serving(status);
        try {
            final String tpl = String.format(
                "http://127.0.0.1:%d/%%s/%%s.eo", server.getAddress().getPort()
            );
            Assertions.assertThrows(
                IOException.class,
                () -> new OyRemote(
                    new UrlOy(tpl, "stub"),
                    new UrlOy(tpl, "stub"),
                    Duration.ofSeconds(5L),
                    "",
                    new OyRemoteTest.Watched(closed)
                ).get("org.eolang.foo").stream(),
                "Expected an IOException for the rejected HTTP status"
            );
            return closed.get();
        } finally {
            server.stop(0);
        }
    }

    // Starts a server that answers every request with one small body.
    private static HttpServer serving(final int status) throws IOException {
        final HttpServer server = HttpServer.create(
            new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0
        );
        server.createContext(
            "/",
            exchange -> {
                final byte[] body = "the body".getBytes(StandardCharsets.UTF_8);
                exchange.sendResponseHeaders(status, body.length);
                exchange.getResponseBody().write(body);
                exchange.close();
            }
        );
        server.start();
        return server;
    }

    private static boolean presence(final Objectionary source, final boolean directory)
        throws IOException {
        final boolean present;
        if (directory) {
            present = source.isDirectory("foo");
        } else {
            present = source.contains("foo");
        }
        return present;
    }

    private static String message(final int status) throws Exception {
        final HttpServer server = OyRemoteTest.serving(status);
        try {
            final String tpl = String.format(
                "http://127.0.0.1:%d/%%s/%%s.eo", server.getAddress().getPort()
            );
            return Assertions.assertThrows(
                IOException.class,
                () -> new OyRemote(
                    new UrlOy(tpl, "stub"),
                    new UrlOy(tpl, "stub")
                ).get("org.eolang.txt.sprintf").stream(),
                "Expected an IOException reporting the rejected HTTP status"
            ).getMessage();
        } finally {
            server.stop(0);
        }
    }

    private static InputStream marked(final byte[] body, final AtomicBoolean closed) {
        return new OyRemoteTest.Marked(OyRemoteTest.input(body), closed);
    }

    private static InputStream input(final byte[] body) {
        return new ByteArrayInputStream(body);
    }

    /**
     * Body handler that reports whether the stream it hands over was closed.
     *
     * <p>The check through the network needs the server to notice that the
     * client went away, which happens when the socket buffers are full and
     * depends on the platform; on Windows the write may outlast any reasonable
     * wait, so a leak is reported although the body was closed. This handler
     * records the close where {@link OyRemote} makes it, on the client.</p>
     *
     * @since 1.0
     */
    private static final class Watched implements HttpResponse.BodyHandler<InputStream> {

        /**
         * Whether the stream was closed.
         */
        private final AtomicBoolean closed;

        /**
         * Ctor.
         *
         * @param shut Whether the stream was closed
         */
        Watched(final AtomicBoolean shut) {
            this.closed = shut;
        }

        @Override
        public HttpResponse.BodySubscriber<InputStream> apply(
            final HttpResponse.ResponseInfo info
        ) {
            return HttpResponse.BodySubscribers.mapping(
                HttpResponse.BodySubscribers.ofByteArray(),
                bytes -> OyRemoteTest.marked(bytes, this.closed)
            );
        }
    }

    /**
     * Stream that marks its close.
     *
     * @since 1.0
     */
    private static final class Marked extends FilterInputStream {

        /**
         * Whether the stream was closed.
         */
        private final AtomicBoolean closed;

        /**
         * Ctor.
         *
         * @param origin The body bytes to read from
         * @param shut Whether the stream was closed
         */
        Marked(final InputStream origin, final AtomicBoolean shut) {
            super(origin);
            this.closed = shut;
        }

        @Override
        public void close() throws IOException {
            this.closed.set(true);
            super.close();
        }
    }
}
