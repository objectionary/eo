/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.List;
import java.util.stream.IntStream;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;

/**
 * Tests for {@link StCounting}.
 *
 * @since 0.64.0
 */
final class StCountingTest {

    @Test
    void countsConcurrentEventsIndependently() {
        final Statistics first = new StCounting();
        final Statistics second = new StCounting();
        IntStream.range(0, 1_000).parallel().forEach(
            ignored -> {
                first.allocated();
                first.dispatched();
                first.dispatched();
                second.dispatched();
            }
        );
        MatcherAssert.assertThat(
            "Each counter records its own concurrent events",
            List.of(
                first.allocations(), first.dispatches(),
                second.allocations(), second.dispatches()
            ),
            Matchers.equalTo(List.of(1_000L, 2_000L, 0L, 1_000L))
        );
    }
}
