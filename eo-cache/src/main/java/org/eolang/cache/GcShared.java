/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.cache;

import com.jcabi.log.Logger;
import java.io.IOException;
import java.nio.file.FileSystemException;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardCopyOption;
import java.util.Comparator;
import java.util.Map;
import java.util.function.Supplier;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.cactoos.BiFunc;
import org.cactoos.Func;
import org.cactoos.Scalar;
import org.cactoos.scalar.IoChecked;

/**
 * The cache that lives on this machine and is reused by later builds.
 *
 * <p>A file is kept under {@code dir/key/hash/tail}, where the key tells the
 * output of one version of the compiler apart from another.</p>
 *
 * @since 0.74
 */
public final class GcShared implements GlobalCache {

    /**
     * Directory of this step inside the machine-wide cache.
     */
    private final Path dir;

    /**
     * The segment that tells one compiler output from another.
     */
    private final String key;

    /**
     * Guard, shared by every file of one run, see {@link ConcurrentCache}.
     */
    private final ConcurrentCache guard;

    /**
     * Ctor.
     *
     * @param dir Directory of this step inside the machine-wide cache
     * @param key The segment that tells one compiler output from another
     */
    public GcShared(final Path dir, final String key) {
        this(dir, key, new ConcurrentCache());
    }

    /**
     * Ctor.
     *
     * @param dir Directory of this step inside the machine-wide cache
     * @param key The segment that tells one compiler output from another
     * @param guard Guard shared with the cache this one was derived from
     */
    private GcShared(final Path dir, final String key, final ConcurrentCache guard) {
        this.dir = dir;
        this.key = key;
        this.guard = guard;
    }

    @Override
    public Footprint footprint(
        final Path tail, final Supplier<String> hash, final Func<Path, String> compile
    ) {
        return (source, target) -> {
            this.guard.apply(
                source, target, tail,
                new Cache(new CachePath(this.dir, this.key, hash, Paths.get(".")), compile)
            );
            return target;
        };
    }

    @Override
    public Footprint kept(
        final Path tail,
        final Supplier<String> hash,
        final BiFunc<Path, Path, Boolean> rewrite,
        final Footprint made
    ) {
        return new FpAppliedWithCache(
            made, new CachePath(this.dir, this.key, hash, tail), rewrite, true
        );
    }

    @Override
    public GlobalCache with(final String segment) {
        return new GcShared(
            this.dir, String.format("%s-%s", this.key, segment), this.guard
        );
    }

    @Override
    public void together(
        final Supplier<String> hash, final Map<String, Path> outputs, final Scalar<?> made
    ) throws IOException {
        final Path entry = this.dir.resolve(this.key).resolve(hash.get());
        if (Files.isDirectory(entry)) {
            for (final Map.Entry<String, Path> output : outputs.entrySet()) {
                GcShared.replace(entry.resolve(output.getKey()), output.getValue());
            }
            Logger.info(this, "Nothing changed, outputs are restored from %[file]s", entry);
        } else {
            new IoChecked<>(made).value();
            Files.createDirectories(entry.getParent());
            final Path temp = Files.createTempDirectory(entry.getParent(), "eo-");
            for (final Map.Entry<String, Path> output : outputs.entrySet()) {
                GcShared.replace(output.getValue(), temp.resolve(output.getKey()));
            }
            try {
                Files.move(temp, entry, StandardCopyOption.ATOMIC_MOVE);
            } catch (final FileSystemException ex) {
                if (!Files.isDirectory(entry)) {
                    throw ex;
                }
            }
        }
    }

    private static void replace(final Path source, final Path target) throws IOException {
        if (Files.exists(target, LinkOption.NOFOLLOW_LINKS)) {
            try (Stream<Path> old = Files.walk(target)) {
                for (final Path path : old.sorted(Comparator.reverseOrder())
                    .collect(Collectors.toList())) {
                    Files.delete(path);
                }
            }
        }
        if (Files.exists(source)) {
            Files.createDirectories(target.toAbsolutePath().getParent());
            try (Stream<Path> fresh = Files.walk(source)) {
                for (final Path path : fresh.collect(Collectors.toList())) {
                    Files.copy(path, target.resolve(source.relativize(path)));
                }
            }
        }
    }
}
