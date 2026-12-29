/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.jcabi.log.Logger;
import java.io.IOException;
import java.io.InputStream;
import java.net.HttpURLConnection;
import java.net.MalformedURLException;
import java.net.URI;
import java.net.URL;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.time.Duration;
import org.cactoos.Input;
import org.cactoos.iterable.IterableOf;

/**
 * The simple HTTP Objectionary server.
 *
 * <p>This class is supposed to be used together with {@link OyCached}.</p>
 *
 * <p>A program is read from {@code raw.githubusercontent.com} and a directory
 * is asked of the GitHub API, because both are meant to be read by a program.
 * The web page under {@code github.com} is not: GitHub answers it with 403 to
 * a client it does not care to serve, and a refusal to answer used to stand
 * for the directory being absent (#9402). The token from the environment, when
 * there is one, is sent along, because the anonymous budget of the API is
 * sixty requests per hour per IP and the runners of a CI share the pool.</p>
 *
 * @since 0.1
 */
final class OyRemote implements Objectionary {

    /**
     * The address template to program.
     */
    private final UrlOy program;

    /**
     * The address template to directory.
     */
    private final UrlOy directory;

    /**
     * HTTP client, configured with proxy when provided.
     */
    private final HttpClient http;

    /**
     * Deadline for connecting and waiting for response headers, per attempt.
     */
    private final Duration timeout;

    /**
     * Token for the GitHub API, may be empty.
     */
    private final String token;

    /**
     * Handler for the body of a downloaded program.
     */
    private final HttpResponse.BodyHandler<InputStream> handler;

    /**
     * Constructor.
     *
     * @param hash Commit hash
     * @param proxies Proxies to use
     */
    OyRemote(final CommitHash hash, final MvnProxy... proxies) {
        this(
            new UrlOy(
                "https://raw.githubusercontent.com/objectionary/home/%s/objects/%s.eo",
                hash
            ),
            new UrlOy(
                "https://api.github.com/repos/objectionary/home/contents/objects/%2$s?ref=%1$s",
                hash
            ),
            proxies
        );
    }

    /**
     * Ctor for testing.
     *
     * @param program Address template to program
     * @param directory Address template to directory
     * @param proxies Proxies to use
     */
    OyRemote(final UrlOy program, final UrlOy directory, final MvnProxy... proxies) {
        this(program, directory, Duration.ofSeconds(30), proxies);
    }

    /**
     * Ctor with a deadline for testing.
     *
     * @param program Address template to program
     * @param directory Address template to directory
     * @param timeout Connection and request timeout
     * @param proxies Proxies to use
     */
    OyRemote(final UrlOy program, final UrlOy directory, final Duration timeout,
        final MvnProxy... proxies) {
        this(program, directory, timeout, System.getenv("GITHUB_TOKEN"), proxies);
    }

    /**
     * Ctor with a token, for testing.
     *
     * @param program Address template to program
     * @param directory Address template to directory
     * @param timeout Connection and request timeout
     * @param token Token for the GitHub API, may be null
     * @param proxies Proxies to use
     */
    OyRemote(final UrlOy program, final UrlOy directory, final Duration timeout,
        final String token, final MvnProxy... proxies) {
        this(
            program, directory, timeout, token,
            HttpResponse.BodyHandlers.ofInputStream(), proxies
        );
    }

    /**
     * Ctor with a token and a body handler, for testing.
     *
     * <p>A test that wants to know whether {@link #fetch(String, URL)} released
     * the body of a rejected response can hand over a handler of its own and
     * watch the stream it returns, instead of waiting for the server to find
     * out that the client went away. The release is then seen where it
     * happens, which makes the check independent of the platform and of the
     * socket buffers of the day.</p>
     *
     * @param program Address template to program
     * @param directory Address template to directory
     * @param timeout Connection and request timeout
     * @param token Token for the GitHub API, may be null
     * @param body Handler for the body of a downloaded program
     * @param proxies Proxies to use
     * @checkstyle ConstructorsCodeFreeCheck (20 lines)
     */
    OyRemote(final UrlOy program, final UrlOy directory, final Duration timeout,
        final String token, final HttpResponse.BodyHandler<InputStream> body,
        final MvnProxy... proxies) {
        this.program = program;
        this.directory = directory;
        this.timeout = timeout;
        this.token = token;
        this.handler = body;
        this.http = OyRemote.client(timeout, proxies);
    }

    @Override
    public String toString() {
        return String.format(
            "Program template: %s%nDirectory template: %s",
            this.program,
            this.directory
        );
    }

    @Override
    public Input get(final String name) throws MalformedURLException {
        final URL url = this.program.value(name);
        Logger.debug(
            this, "The object '%s' will be pulled from %s...",
            name, url
        );
        return () -> this.fetch(name, url);
    }

    @Override
    public boolean contains(final String name) throws IOException {
        return this.isProgram(name) || this.isDirectory(name);
    }

    @Override
    public boolean isDirectory(final String name) throws IOException {
        return this.exists(this.directory.value(name));
    }

    @Override
    public boolean isProgram(final String name) throws IOException {
        return this.exists(this.program.value(name));
    }

    @Override
    public Iterable<String> children(final String pkg) {
        Logger.debug(
            this,
            "The remote objectionary can't list the package '%s' cheaply, so no objects are returned; enumeration is done through the objects index instead",
            pkg
        );
        return new IterableOf<>();
    }

    private boolean exists(final URL url) throws IOException {
        final int code = this.send(url, HttpResponse.BodyHandlers.discarding()).statusCode();
        if (code == HttpURLConnection.HTTP_CLIENT_TIMEOUT || code == 429
            || code >= HttpURLConnection.HTTP_INTERNAL_ERROR && code < 600) {
            throw new IOException(
                String.format("Transient HTTP error %d for %s, will retry", code, url)
            );
        }
        if (code == HttpURLConnection.HTTP_FORBIDDEN) {
            throw new IOException(
                String.format(
                    "HTTP error %d for %s, where a refusal to serve the request is no answer about presence",
                    code, url
                )
            );
        }
        return code >= HttpURLConnection.HTTP_OK && code < HttpURLConnection.HTTP_BAD_REQUEST;
    }

    private InputStream fetch(final String name, final URL url) throws IOException {
        final HttpResponse<InputStream> response;
        try {
            response = this.send(url, this.handler);
        } catch (final IOException ex) {
            throw new IOException(
                String.format("Failed to download EO object '%s' from %s", name, url),
                ex
            );
        }
        final int code = response.statusCode();
        final InputStream body = response.body();
        if (code == HttpURLConnection.HTTP_CLIENT_TIMEOUT || code == 429) {
            body.close();
            throw new IOException(
                String.format("Transient HTTP error %d for %s, will retry", code, url)
            );
        }
        if (code == HttpURLConnection.HTTP_NOT_FOUND) {
            body.close();
            throw new IOException(
                String.format(
                    "EO object '%s' is not found in this GitHub repository: https://github.com/objectionary/home by url: %s. This means that you either misspelled the name of it or simply referred to your own local object somewhere in your code as if it was an object of 'org.eolang' package. Check the sources and make sure you always use +alias meta when you refer to an object outside of 'org.eolang', even if this object belongs to your package.",
                    name,
                    url
                )
            );
        }
        if (code < HttpURLConnection.HTTP_OK || code >= HttpURLConnection.HTTP_BAD_REQUEST) {
            body.close();
            throw new IOException(
                String.format(
                    "Failed to download EO object '%s' from %s, HTTP error %d",
                    name, url, code
                )
            );
        }
        return body;
    }

    private <T> HttpResponse<T> send(
        final URL url, final HttpResponse.BodyHandler<T> reader
    ) throws IOException {
        final HttpRequest.Builder request = HttpRequest.newBuilder()
            .uri(URI.create(url.toString()))
            .timeout(this.timeout)
            .GET();
        if (this.token != null && !this.token.isEmpty()) {
            request.header("Authorization", String.format("Bearer %s", this.token));
        }
        try {
            return this.http.send(request.build(), reader);
        } catch (final InterruptedException ex) {
            Thread.currentThread().interrupt();
            throw new IOException(ex);
        }
    }

    private static HttpClient client(final Duration timeout, final MvnProxy... proxies) {
        final HttpClient.Builder builder = HttpClient.newBuilder()
            .connectTimeout(timeout)
            .followRedirects(HttpClient.Redirect.NORMAL);
        if (proxies.length > 0) {
            builder.proxy(new NonProxyHostsSelector(proxies[0]));
            proxies[0].credentials().ifPresent(builder::authenticator);
        }
        return builder.build();
    }
}
