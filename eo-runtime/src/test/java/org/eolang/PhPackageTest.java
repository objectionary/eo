/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import com.yegor256.Together;
import java.util.stream.Stream;
import org.eolang.EO_org.EO_eolang.EOprobe;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

/**
 * Test case for {@link PhPackage}.
 *
 * @since 0.24
 */
final class PhPackageTest {

    @Test
    void buildsAMemberOnceUnderManyThreads() {
        final Phi pkg = new PhPackage("org.eolang");
        new Together<>(thread -> pkg.take("probe")).asList();
        MatcherAssert.assertThat(
            "a first take from many threads must build the member once, but every thread built its own",
            EOprobe.BUILT.get(),
            Matchers.equalTo(1)
        );
    }

    @Test
    void namesTheObjectItRefusesToPut() {
        MatcherAssert.assertThat(
            "the message must name the object by its forma, while it named a Java class",
            Assertions.assertThrows(
                ExFailure.class,
                () -> new PhPackage("org.eolang").put(0, new Data.ToPhi(1.0)),
                "putting into a package object must fail"
            ).getMessage(),
            Matchers.containsString(
                "Can't #put(0, Φ.number) to package object \"org.eolang\""
            )
        );
    }

    @Test
    void printsGlobalScopeAsTerm() {
        MatcherAssert.assertThat(
            "Global package must render its name as φ-term, but it didnt",
            Phi.Φ.φTerm(),
            Matchers.equalTo("Φ")
        );
    }

    @Test
    void copiesObject() {
        MatcherAssert.assertThat(
            "Every take() should return new instance, but it didn't",
            Phi.Φ.take("seq"),
            Matchers.not(
                Matchers.equalTo(
                    Phi.Φ.take("seq")
                )
            )
        );
    }

    @Test
    void doesNotSetRhoToGlobalObject() {
        Assertions.assertThrows(
            ExUnset.class,
            () -> Phi.Φ.take(Phi.RHO),
            String.format(
                "Global object '%s' must not have %s attribute",
                PhPackage.GLOBAL, Phi.RHO
            )
        );
    }

    @Test
    void doesNotNeedRho() {
        MatcherAssert.assertThat(
            "The global object must never ask a dispatch for a receiver",
            Phi.Φ.needsRho(),
            Matchers.is(false)
        );
    }

    @Test
    void keepsRhoOnceBound() {
        final Phi pckg = new PhPackage("test-rho");
        pckg.put(Phi.RHO, Phi.Φ);
        MatcherAssert.assertThat(
            String.format("A package must hand back the %s bound into it", Phi.RHO),
            pckg.take(Phi.RHO),
            Matchers.equalTo(Phi.Φ)
        );
    }

    @Test
    void refusesOrdinaryAttribute() {
        MatcherAssert.assertThat(
            "Exception message must name the attribute a package cannot hold",
            Assertions.assertThrows(
                ExFailure.class,
                () -> new PhPackage("test-put").put("injected", Phi.Φ),
                "A package must refuse an attribute its take() could never hand back"
            ).getMessage(),
            Matchers.containsString("injected")
        );
    }

    @Test
    void setsRhoToObject() {
        final Phi pckg = Phi.Φ;
        MatcherAssert.assertThat(
            String.format(
                "The %s attribute must be set to package object on dispatch",
                Phi.RHO
            ),
            pckg.take("bytes$eq").take(Phi.RHO),
            Matchers.equalTo(pckg)
        );
    }

    @Test
    void stopsNeedingRhoAfterDispatch() {
        MatcherAssert.assertThat(
            String.format(
                "A package member must not still await %s once dispatch has bound it",
                Phi.RHO
            ),
            Phi.Φ.take("bytes$eq").needsRho(),
            Matchers.is(false)
        );
    }

    @Test
    void findsLongClass() {
        MatcherAssert.assertThat(
            "Package should resolve class with '$' in the name, but it didn't",
            Phi.Φ.take("bytes$eq").copy(),
            Matchers.instanceOf(Phi.class)
        );
    }

    @ParameterizedTest
    @MethodSource("attributes")
    void retrievesAttribute(final String attribute, final Class<?> expected) {
        MatcherAssert.assertThat(
            String.format(
                "Attribute '%s' should be instance of %s, but it wasn't",
                attribute, expected.getSimpleName()
            ),
            Phi.Φ.take(attribute),
            Matchers.instanceOf(expected)
        );
    }

    @Test
    void throwsExceptionIfCantInstantiateObject() {
        Assertions.assertThrows(
            ExFailure.class,
            () -> Phi.Φ.take("failed"),
            "Should throw if object cannot be instantiated, but it was"
        );
    }

    @Test
    @Timeout(30L)
    void suggestsFullyQualifiedObjectsFromDirectories() {
        MatcherAssert.assertThat(
            "The first suggestion must retain the complete package name",
            Assertions.assertThrows(
                ExFailure.class,
                () -> new PhPackage("Φ.org.eolang").take("dumy"),
                "The misspelled object must fail to load"
            ).getMessage(),
            Matchers.containsString(String.format("%n%nDid you mean?%n  - org.eolang.dummy"))
        );
    }

    @Test
    void throwsExceptionIfCantFindPackageInfo() {
        MatcherAssert.assertThat(
            "Exception message must mention missing package-info.class",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Phi.Φ.take("test.package-info"),
                "We should throw if package-info.class is missing"
            ).getMessage(),
            Matchers.startsWith(
                "Couldn't find object 'Φ.test' because there's no class 'org.eolang.EOtest' or package-info class: 'org.eolang.EO_test.package-info', at least one of them must exist"
            )
        );
    }

    @Test
    void returnsSelfOnCopy() {
        final Phi pckg = Phi.Φ;
        MatcherAssert.assertThat(
            "Package object should return itself on copying",
            pckg.copy(),
            Matchers.is(pckg)
        );
    }

    @Test
    void returnsForma() {
        MatcherAssert.assertThat(
            "Should return valid forma",
            Phi.Φ.forma(),
            Matchers.equalTo(PhPackage.GLOBAL)
        );
    }

    @Test
    void returnsLocator() {
        MatcherAssert.assertThat(
            "locator of the DEFAULT_PACKAGE must be ?:?:?, but is wasn't",
            Phi.Φ.locator(),
            Matchers.equalTo("?:?:?")
        );
    }

    @Test
    void findsAttributesInThreads() {
        MatcherAssert.assertThat(
            "Should take an attribute in multiple threads",
            new Together<>(
                thread -> Phi.Φ.take("nop") instanceof PhPackage
            ),
            Matchers.allOf(
                Matchers.not(Matchers.hasItem(true))
            )
        );
    }

    private static Stream<Arguments> attributes() {
        return Stream.of(
            Arguments.of("bytes$eq", EObytes$EOeq.class),
            Arguments.of("dataized", EOdataized.class)
        );
    }
}
