/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

package org.eolang;

import java.util.Arrays;
import java.util.HashMap;
import java.util.Map;
import java.util.Optional;
import java.util.function.IntFunction;
import org.eolang.sys.Buffer;

/**
 * Dynamic memory.
 *
 * <p>EO has no threads, so nothing here is guarded against them. A JVM that
 * runs tests of EO objects must run them one at a time.</p>
 *
 * @since 0.19
 */
final class Heaps {

    /**
     * The only one.
     */
    static final Heaps INSTANCE = new Heaps();

    /**
     * All.
     */
    private final Map<Integer, byte[]> blocks;

    /**
     * Next identifier to hand out.
     */
    private int next;

    /**
     * Ctor.
     */
    private Heaps() {
        this.blocks = new HashMap<>(0);
    }

    /**
     * Allocate a block in memory, let the scope use it, and free it afterwards.
     *
     * @param size How many bytes
     * @param scope What to do with the identifier of the block
     * @param <T> Type of what the scope returns
     * @return What the scope returns
     */
    <T> T malloc(final int size, final IntFunction<T> scope) {
        final int identifier = this.malloc(size);
        try {
            return scope.apply(identifier);
        } finally {
            this.free(identifier);
        }
    }

    /**
     * Get size of allocated block in memory by provided identifier.
     *
     * @param identifier Identifier of block in memory
     * @return Size
     */
    int size(final int identifier) {
        if (!this.blocks.containsKey(identifier)) {
            throw new ExFailure(
                "Block in memory by identifier '%d' is not allocated, can't get size",
                identifier
            );
        }
        return this.blocks.get(identifier).length;
    }

    /**
     * Resize allocated block in memory.
     *
     * @param identifier Identifier of block
     * @param size New size
     */
    void resize(final int identifier, final int size) {
        if (size < 0) {
            throw new ExFailure(
                "Can't change size of block in memory by identifier '%d' to negative '%d'",
                identifier, size
            );
        }
        if (!this.blocks.containsKey(identifier)) {
            throw new ExFailure(
                "Block in memory by identifier '%d' is not allocated, can't resize",
                identifier
            );
        }
        final byte[] bytes = this.blocks.get(identifier);
        final byte[] resized = new Buffer(
            String.format("the new size of the block '%d'", identifier), size
        ).it();
        System.arraycopy(bytes, 0, resized, 0, Math.min(bytes.length, size));
        this.blocks.put(identifier, resized);
    }

    /**
     * The bytes of the given range, if it fits inside the allocated block —
     * the single source of truth for the read-bounds rule.
     *
     * <p>A block that is not allocated can't be read, so this is an
     * {@link ExFailure}. A range that exceeds an allocated block is
     * an empty answer, so the caller can fall back rather than read
     * garbage.</p>
     *
     * <p>The answer carries the size of the block as well, because a caller
     * that falls back has to say how many bytes were allocated.</p>
     *
     * @param identifier Identifier of the block
     * @param offset Offset to start reading from
     * @param length Length of bytes to read
     * @return The bytes, or nothing if the range lies outside the block,
     *  together with the size of the block
     */
    Fetched fetched(final int identifier, final int offset, final int length) {
        if (!this.blocks.containsKey(identifier)) {
            throw new ExFailure(
                "Block in memory by identifier '%d' is not allocated, can't read",
                identifier
            );
        }
        final byte[] block = this.blocks.get(identifier);
        final Optional<byte[]> out;
        if (offset >= 0 && length >= 0 && (long) offset + length <= block.length) {
            out = Optional.of(Arrays.copyOfRange(block, offset, offset + length));
        } else {
            out = Optional.empty();
        }
        return new Fetched(out, block.length);
    }

    /**
     * Write given data to the block in memory by given identifier.
     *
     * @param identifier Identifier of the pointer
     * @param offset Writing offset
     * @param data Data to write
     */
    void write(final int identifier, final int offset, final byte[] data) {
        if (!this.blocks.containsKey(identifier)) {
            throw new ExFailure(
                "Can't write a block in memory with identifier '%d' because it's not allocated",
                identifier
            );
        }
        if (offset < 0) {
            throw new ExFailure(
                "Block '%d': can't write at negative offset '%d'",
                identifier, offset
            );
        }
        final long end = (long) offset + data.length;
        if (end > Integer.MAX_VALUE) {
            throw new ExFailure(
                "Block '%d': can't write at offset '%d', resulting size '%d' is too large for int",
                identifier, offset, end
            );
        }
        final byte[] source = this.blocks.get(identifier);
        final int length = source.length;
        if (length < end) {
            throw new ExFailure(
                "Can't write '%d' bytes with offset '%d' to the block with identifier '%d', because only '%d' were allocated",
                data.length,
                offset,
                identifier,
                length
            );
        }
        System.arraycopy(data, 0, source, offset, data.length);
    }

    private int malloc(final int size) {
        if (size < 0) {
            throw new ExFailure(
                "Can't allocate block in memory with negative size '%d'",
                size
            );
        }
        final int identifier = this.next;
        if (identifier < 0) {
            throw new ExFailure(
                "Can't allocate a block in memory, ran out of identifiers"
            );
        }
        this.next += 1;
        this.blocks.put(identifier, new Buffer("a new block in memory", size).it());
        return identifier;
    }

    private void free(final int identifier) {
        if (!this.blocks.containsKey(identifier)) {
            throw new ExFailure(
                "Can't free a block in memory with identifier '%d' because it's not allocated",
                identifier
            );
        }
        this.blocks.remove(identifier);
    }
}
