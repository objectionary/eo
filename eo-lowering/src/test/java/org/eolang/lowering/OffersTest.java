/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import java.util.Map;
import org.cactoos.list.ListOf;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;

/**
 * Test case for {@link Offers}.
 *
 * @since 0.64.0
 */
final class OffersTest {

    @Test
    void offersNamelessHelperToNamedObjectAroundItsParent() {
        MatcherAssert.assertThat(
            "a helper two levels below the named object must be offered to it, but it was not",
            new Offers(
                "Φ.number.sine",
                new ListOf<>("3\tΦ.number.sine.a🌵16-4.a🌵17-6"),
                Map.of(
                    "Φ.number.sine", new ListOf<>(),
                    "Φ.number.sine.a🌵16-4.a🌵17-6", new ListOf<>("<factor/>")
                )
            ),
            Matchers.contains("<factor/>")
        );
    }

    @Test
    void hidesNamelessHelperFromSiblingOfItsNamedObject() {
        MatcherAssert.assertThat(
            "a helper of one object must not be offered to another one, but it was",
            new Offers(
                "Φ.number.sinel",
                new ListOf<>("3\tΦ.number.sine.a🌵71-2"),
                Map.of(
                    "Φ.number.sinel", new ListOf<>(),
                    "Φ.number.sine.a🌵71-2", new ListOf<>("<poly/>")
                )
            ),
            Matchers.emptyIterable()
        );
    }

    @Test
    void offersNamedHelperOnlyToItsParent() {
        MatcherAssert.assertThat(
            "a named helper must not be offered above its parent, but it was",
            new Offers(
                "Φ.text.regex",
                new ListOf<>("3\tΦ.text.regex.pattern.head", "4\tΦ.text.regex.pattern"),
                Map.of(
                    "Φ.text.regex", new ListOf<>(),
                    "Φ.text.regex.pattern.head", new ListOf<>("<head/>"),
                    "Φ.text.regex.pattern", new ListOf<>("<pattern/>")
                )
            ),
            Matchers.contains("<pattern/>")
        );
    }

    @Test
    void hidesHelperFromItselfAndFromEarlierOne() {
        MatcherAssert.assertThat(
            "a helper must get neither itself nor a later one, but it did",
            new Offers(
                "Φ.bytes.wide.a🌵14-4",
                new ListOf<>("6\tΦ.bytes.wide.a🌵14-4", "7\tΦ.bytes.wide.a🌵33-8"),
                Map.of(
                    "Φ.bytes.wide.a🌵14-4", new ListOf<>("<own/>"),
                    "Φ.bytes.wide.a🌵33-8", new ListOf<>("<late/>")
                )
            ),
            Matchers.emptyIterable()
        );
    }

    @Test
    void offersEarlierHelperToLaterOne() {
        MatcherAssert.assertThat(
            "a helper must get the one before it, but it did not",
            new Offers(
                "Φ.bytes.wide.a🌵33-8",
                new ListOf<>("6\tΦ.bytes.wide.a🌵14-4", "7\tΦ.bytes.wide.a🌵33-8"),
                Map.of(
                    "Φ.bytes.wide.a🌵14-4", new ListOf<>("<early/>"),
                    "Φ.bytes.wide.a🌵33-8", new ListOf<>("<own/>")
                )
            ),
            Matchers.contains("<early/>")
        );
    }

    @Test
    void hidesOuterHelperFromHelperInsideIt() {
        MatcherAssert.assertThat(
            "a helper must not get the one it is inside of, but it did",
            new Offers(
                "Φ.bytes.wide.a🌵14-4.a🌵15-6",
                new ListOf<>("6\tΦ.bytes.wide.a🌵14-4", "7\tΦ.bytes.wide.a🌵14-4.a🌵15-6"),
                Map.of(
                    "Φ.bytes.wide.a🌵14-4", new ListOf<>("<outer/>"),
                    "Φ.bytes.wide.a🌵14-4.a🌵15-6", new ListOf<>("<inner/>")
                )
            ),
            Matchers.emptyIterable()
        );
    }

    @Test
    void offersInnerHelperToHelperAroundIt() {
        MatcherAssert.assertThat(
            "a helper must get the later one inside it, but it did not",
            new Offers(
                "Φ.bytes.wide.a🌵14-4",
                new ListOf<>("6\tΦ.bytes.wide.a🌵14-4", "7\tΦ.bytes.wide.a🌵14-4.a🌵15-6"),
                Map.of(
                    "Φ.bytes.wide.a🌵14-4", new ListOf<>("<outer/>"),
                    "Φ.bytes.wide.a🌵14-4.a🌵15-6", new ListOf<>("<inner/>")
                )
            ),
            Matchers.contains("<inner/>")
        );
    }
}
