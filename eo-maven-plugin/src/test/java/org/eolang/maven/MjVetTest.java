/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.nio.file.Path;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link MjVet}.
 *
 * @since 0.64.0
 */
@ExtendWith(MktmpResolver.class)
final class MjVetTest {

    @Test
    void failsOnAVoidBoundToTwoKindsOfObjectsWhenAsked(@Mktmp final Path temp) {
        Assertions.assertThrows(
            IllegalStateException.class,
            () -> new FakeMaven(temp).withProgram(
                String.join(
                    System.lineSeparator(),
                    "[] > zoo",
                    "  hold owl > p",
                    "  hold elk > q",
                    "  [y] > hold",
                    "    y.legs > @",
                    "  [] > owl",
                    "  [] > elk",
                    ""
                )
            ).with("rigid", true).execute(MjParse.class).execute(MjInfer.class)
                .execute(MjVet.class),
            "a void bound to two kinds of objects must stop the build when asked to, but it didnt"
        );
    }

    @Test
    void passesOnAVoidBoundToTwoKindsOfObjectsByDefault(@Mktmp final Path temp) {
        Assertions.assertDoesNotThrow(
            () -> new FakeMaven(temp).withProgram(
                String.join(
                    System.lineSeparator(),
                    "[] > farm",
                    "  keep hen > m",
                    "  keep yak > n",
                    "  [z] > keep",
                    "    z.legs > @",
                    "  [] > hen",
                    "  [] > yak",
                    ""
                )
            ).execute(MjParse.class).execute(MjInfer.class).execute(MjVet.class),
            "a void bound to two kinds of objects must not stop the build unless asked to, but it did"
        );
    }

    @Test
    void passesOnAVoidItsOwnerNeverTouchesWhenAsked(@Mktmp final Path temp) {
        Assertions.assertDoesNotThrow(
            () -> new FakeMaven(temp).withProgram(
                String.join(
                    System.lineSeparator(),
                    "[] > pond",
                    "  pass carp > r",
                    "  pass newt > s",
                    "  [v] > pass",
                    "    v > @",
                    "  [] > carp",
                    "  [] > newt",
                    ""
                )
            ).with("rigid", true).execute(MjParse.class).execute(MjInfer.class)
                .execute(MjVet.class),
            "a void bound to two kinds of objects its owner never touches must not stop the build, even when asked to, but it did"
        );
    }

    @Test
    void passesWithoutMixedVoidsWhenAsked(@Mktmp final Path temp) {
        Assertions.assertDoesNotThrow(
            () -> new FakeMaven(temp).withProgram(
                String.join(
                    System.lineSeparator(),
                    "[] > den",
                    "  wrap fox > u",
                    "  wrap fox > w",
                    "  [t] > wrap",
                    "    t > @",
                    "  [] > fox",
                    ""
                )
            ).with("rigid", true).execute(MjParse.class).execute(MjInfer.class)
                .execute(MjVet.class),
            "a program without mixed voids must not stop the build, even when asked to, but it did"
        );
    }

    @Test
    void failsOnAPlainDotOnAnObjectThatMayBeTerminated(@Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "a plain dot on an object that may be T must stop the build, but it didnt",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new FakeMaven(temp).withProgram(
                    String.join(
                        System.lineSeparator(),
                        "[] > cave",
                        "  T > bat",
                        "  bat.wings > p",
                        ""
                    )
                ).execute(MjParse.class).execute(MjInfer.class).execute(MjVet.class)
            ).getCause().getCause().getMessage(),
            Matchers.containsString("does not fit")
        );
    }

    @Test
    void passesOnAFragileDotOnAnObjectThatMayBeTerminated(@Mktmp final Path temp) {
        Assertions.assertDoesNotThrow(
            () -> new FakeMaven(temp).withProgram(
                String.join(
                    System.lineSeparator(),
                    "[] > nest",
                    "  T > wasp",
                    "  wasp?.sting > q",
                    ""
                )
            ).execute(MjParse.class).execute(MjInfer.class).execute(MjVet.class),
            "a fragile dot on an object that may be T must not stop the build, but it did"
        );
    }

    @Test
    void failsOnAFragileDotOnAnObjectThatIsNeverTerminated(@Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "a fragile dot on an object that is never T must stop the build, but it didnt",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new FakeMaven(temp).withProgram(
                    String.join(
                        System.lineSeparator(),
                        "[] > barn",
                        "  owl?.claws > r",
                        "  [] > owl",
                        "    [] > claws",
                        ""
                    )
                ).execute(MjParse.class).execute(MjInfer.class).execute(MjVet.class)
            ).getCause().getCause().getMessage(),
            Matchers.containsString("does not fit")
        );
    }

    @Test
    void passesOnAPlainDotOnAnObjectThatIsNeverTerminated(@Mktmp final Path temp) {
        Assertions.assertDoesNotThrow(
            () -> new FakeMaven(temp).withProgram(
                String.join(
                    System.lineSeparator(),
                    "[] > hive",
                    "  bee.wings > s",
                    "  [] > bee",
                    "    [] > wings",
                    ""
                )
            ).execute(MjParse.class).execute(MjInfer.class).execute(MjVet.class),
            "a plain dot on an object that is never T must not stop the build, but it did"
        );
    }
}
