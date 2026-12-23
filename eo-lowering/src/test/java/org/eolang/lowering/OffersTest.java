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
                    "Φ.text.regex.pattern.head", new ListOf<>("<head/>"),
                    "Φ.text.regex.pattern", new ListOf<>("<pattern/>")
                )
            ),
            Matchers.contains("<pattern/>")
        );
    }

    @Test
    void hidesNamelessHelperFromItself() {
        MatcherAssert.assertThat(
            "a helper must not be offered to itself, but it was",
            new Offers(
                "Φ.bytes.wide.a🌵14-4",
                new ListOf<>("3\tΦ.bytes.wide.a🌵14-4", "4\tΦ.bytes.wide.a🌵33-8"),
                Map.of(
                    "Φ.bytes.wide.a🌵14-4", new ListOf<>("<own/>"),
                    "Φ.bytes.wide.a🌵33-8", new ListOf<>("<other/>")
                )
            ),
            Matchers.contains("<other/>")
        );
    }
}
