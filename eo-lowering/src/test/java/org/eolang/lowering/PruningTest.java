/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.xml.XMLDocument;
import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import org.cactoos.list.ListOf;
import org.cactoos.map.MapEntry;
import org.cactoos.map.MapOf;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.hamcrest.io.FileMatchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Tests of the class {@link Pruning}.
 *
 * @since 0.64.0
 */
@ExtendWith(MktmpResolver.class)
final class PruningTest {

    @Test
    void keepsBothPackagesAcrossCopies(@Mktmp final Path temp) throws IOException {
        final Path first = PruningTest.app(temp, "foo");
        final Path second = PruningTest.app(temp, "bar");
        new Pruning(new ListOf<>(first, second)).exec(temp);
        final Path root = temp.resolve("1-planting");
        final List<List<?>> found = new ArrayList<>(8);
        found.add(new ArrayList<>(new ListOf<>(new Copies(temp))));
        found.addAll(PruningTest.locs(root, "/object/o/@loc"));
        new Pruning(Collections.singleton(first)).exec(temp);
        found.add(new ArrayList<>(new ListOf<>(new Copies(temp))));
        final Path home = Files.createDirectories(temp.resolve("patching"));
        final Path table = home.resolve("rendered.tsv");
        Files.writeString(table, String.format("1\tΦ.foo.app%n2\tΦ.bar.app%n"));
        new Patching(new ListOf<>(first, second), home).exec(home);
        found.add(Files.readAllLines(home.resolve("patched.tsv")));
        found.addAll(
            PruningTest.locs(home.resolve("1-patched"), "/object/o[o[@name='φ']/o[@name='λ']]/@loc")
        );
        Files.writeString(table, String.format("1\tΦ.foo.app%n"));
        new Patching(new ListOf<>(second, first), home).exec(home);
        found.add(Files.readAllLines(home.resolve("patched.tsv")));
        MatcherAssert.assertThat(
            "both package copies must be distinct and stale siblings removed", found,
            Matchers.contains(
                new ListOf<>(root.resolve("bar/app.xmir"), root.resolve("foo/app.xmir")),
                new ListOf<>("Φ.foo.app"), new ListOf<>("Φ.bar.app"),
                Collections.singletonList(root.resolve("app.xmir")),
                new ListOf<>("bar/app.xmir", "foo/app.xmir"),
                new ListOf<>("Φ.foo.app"), new ListOf<>("Φ.bar.app"),
                new ListOf<>("foo/app.xmir")
            )
        );
    }

    @Test
    void prunesIntoThePlantingOfAnEarlierBuild(@Mktmp final Path temp) throws IOException {
        Files.createDirectories(temp.resolve("3-planting"));
        new Pruning(
            Collections.singletonList(
                PruningTest.parsed(
                    temp.resolve("calm.xmir"), String.format("[] > calm%n  42 > @%n")
                )
            )
        ).exec(temp);
        MatcherAssert.assertThat(
            "the copy must land in the planting of an earlier build, but it didnt",
            temp.resolve("3-planting/calm.xmir").toFile(),
            FileMatchers.anExistingFile()
        );
    }

    @Test
    void cutsACheckOutOfAnObject(@Mktmp final Path temp) throws IOException {
        new Pruning(
            Collections.singletonList(
                PruningTest.parsed(
                    temp.resolve("flag.xmir"),
                    String.format(
                        "[a] > flag%n  a.not > @%n  ++> can-flip-a-lie%n    true > @%n"
                    )
                )
            )
        ).exec(temp);
        MatcherAssert.assertThat(
            "the copy must hold no test, but it does",
            new XMLDocument(temp.resolve("1-planting/flag.xmir"))
                .nodes("//o[starts-with(@name, 'p🌵')]"),
            Matchers.empty()
        );
    }

    @Test
    void cutsAFailingCheckOutOfAnObject(@Mktmp final Path temp) throws IOException {
        new Pruning(
            Collections.singletonList(
                PruningTest.parsed(
                    temp.resolve("gate.xmir"),
                    String.format(
                        "[a] > gate%n  a.not > @%n  --> stops-on-a-missing-void%n    gate.plus 7 > @%n"
                    )
                )
            )
        ).exec(temp);
        MatcherAssert.assertThat(
            "the copy must hold no failing test, but it does",
            new XMLDocument(temp.resolve("1-planting/gate.xmir"))
                .nodes("//o[starts-with(@name, 'n🌵')]"),
            Matchers.empty()
        );
    }

    @Test
    void cutsACheckOutOfANestedFormation(@Mktmp final Path temp) throws IOException {
        new Pruning(
            Collections.singletonList(
                PruningTest.parsed(
                    temp.resolve("outer.xmir"),
                    String.format(
                        String.join(
                            "%n",
                            "[a] > outer",
                            "  inner > @",
                            "  [b] > inner",
                            "    b.times 3 > @",
                            "    ++> can-triple-eleven",
                            "      33.eq (inner 11) > @",
                            ""
                        )
                    )
                )
            )
        ).exec(temp);
        MatcherAssert.assertThat(
            "the copy must hold no test at any depth, but it does",
            new XMLDocument(temp.resolve("1-planting/outer.xmir"))
                .nodes("//o[starts-with(@name, 'p🌵')]"),
            Matchers.empty()
        );
    }

    @Test
    void keepsTheBindingsAroundTheCheck(@Mktmp final Path temp) throws IOException {
        new Pruning(
            Collections.singletonList(
                PruningTest.parsed(
                    temp.resolve("pair.xmir"),
                    String.format(
                        String.join(
                            "%n",
                            "[x y] > pair",
                            "  x.plus y > @",
                            "  ++> can-add-two-and-five",
                            "    7.eq (pair 2 5) > @",
                            "  x.minus y > gap",
                            ""
                        )
                    )
                )
            )
        ).exec(temp);
        MatcherAssert.assertThat(
            "the bindings on both sides of the test must stay, but they dont",
            new XMLDocument(temp.resolve("1-planting/pair.xmir"))
                .nodes("/object/o[@name='pair'][o[@name='φ']][o[@name='gap']][count(o) = 4]"),
            Matchers.not(Matchers.empty())
        );
    }

    @Test
    void turnsATerminatorIntoACopyOfTheThrow(@Mktmp final Path temp) throws IOException {
        new Pruning(
            Collections.singletonList(
                PruningTest.parsed(
                    temp.resolve("broken.xmir"),
                    String.format("[x] > broken%n  T \"no way\" > @%n")
                )
            )
        ).exec(temp);
        MatcherAssert.assertThat(
            "the terminator must become a copy of the throw with its message, but it doesnt",
            new XMLDocument(temp.resolve("1-planting/broken.xmir"))
                .nodes("//o[@base='Φ.l🌵.throw']/o[@as='x' and @base='Φ.string']"),
            Matchers.hasSize(1)
        );
    }

    @Test
    void leavesNoTerminatorInTheCopy(@Mktmp final Path temp) throws IOException {
        new Pruning(
            Collections.singletonList(
                PruningTest.parsed(
                    temp.resolve("guard.xmir"),
                    String.format(
                        String.join(
                            "%n",
                            "[a] > guard",
                            "  if. > @",
                            "    a.gt 0",
                            "    a",
                            "    T \"negative\"",
                            "  T > nothing",
                            ""
                        )
                    )
                )
            )
        ).exec(temp);
        MatcherAssert.assertThat(
            "the copy must hold no terminator, but it does",
            new XMLDocument(temp.resolve("1-planting/guard.xmir")).nodes("//o[@base='⊥']"),
            Matchers.empty()
        );
    }

    @Test
    void dropsTheCopyOfASourceTheBuildNoLongerHas(@Mktmp final Path temp)
        throws IOException {
        final Path stale = Files.write(
            Files.createDirectories(temp.resolve("1-planting")).resolve("gone.xmir"),
            "<object/>".getBytes(StandardCharsets.UTF_8)
        );
        new Pruning(
            Collections.singletonList(
                PruningTest.parsed(
                    temp.resolve("kept.xmir"), String.format("[a] > kept%n  a > @%n")
                )
            )
        ).exec(temp);
        MatcherAssert.assertThat(
            "the copy of a source the build no longer has must be gone, but it stays",
            stale.toFile(),
            Matchers.not(FileMatchers.anExistingFile())
        );
    }

    @Test
    void failsNamingTheSourceThatTakesTheNameOfAnother(@Mktmp final Path temp)
        throws IOException {
        final Path first = PruningTest.parsed(
            Files.createDirectories(temp.resolve("one")).resolve("twin.xmir"),
            String.format("[a] > twin%n  a > @%n")
        );
        final Path second = PruningTest.parsed(
            Files.createDirectories(temp.resolve("two")).resolve("twin.xmir"),
            String.format("[b] > twin%n  b > @%n")
        );
        MatcherAssert.assertThat(
            "the failure must name the file two sources are named after, but it doesnt",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new Pruning(new ListOf<>(first, second)).exec(temp),
                "two sources of one name must fail the pruning"
            ).getMessage(),
            Matchers.containsString("twin.xmir")
        );
    }

    @Test
    void givesAnIfTheBytesOfItsSite(@Mktmp final Path temp) throws IOException {
        new Pruning(
            Collections.singletonList(
                PruningTest.dealphaed(
                    temp.resolve("pick.xmir"),
                    String.format("[c] > pick%n  c.if > @%n    1%n    2%n"),
                    new MapOf<String, String>(
                        new MapEntry<>("Φ.pick.φ.α0", "v🌵left"),
                        new MapEntry<>("Φ.pick.φ.α1", "v🌵right")
                    )
                )
            )
        ).exec(temp);
        MatcherAssert.assertThat(
            "the if must take eight bytes of its site, but it doesnt",
            new XMLDocument(temp.resolve("1-planting/pick.xmir"))
                .xpath("//o[ends-with(@base, '.if')]/o[@as='site🌵']/text()"),
            Matchers.contains(Matchers.matchesPattern("([0-9A-F]{2}-){7}[0-9A-F]{2}"))
        );
    }

    @Test
    void givesTwoIfsTwoSites(@Mktmp final Path temp) throws IOException {
        new Pruning(
            Collections.singletonList(
                PruningTest.dealphaed(
                    temp.resolve("both.xmir"),
                    String.format(
                        String.join(
                            "%n",
                            "[c d] > both",
                            "  c.if > @",
                            "    1",
                            "    2",
                            "  d.if > other",
                            "    3",
                            "    4",
                            ""
                        )
                    ),
                    new MapOf<String, String>(
                        new MapEntry<>("Φ.both.φ.α0", "v🌵left"),
                        new MapEntry<>("Φ.both.φ.α1", "v🌵right"),
                        new MapEntry<>("Φ.both.other.α0", "v🌵left"),
                        new MapEntry<>("Φ.both.other.α1", "v🌵right")
                    )
                )
            )
        ).exec(temp);
        MatcherAssert.assertThat(
            "two ifs must take two different sites, but they dont",
            new HashSet<>(
                new XMLDocument(temp.resolve("1-planting/both.xmir"))
                    .xpath("//o[@as='site🌵']/text()")
            ),
            Matchers.hasSize(2)
        );
    }

    @Test
    void givesTheForkOfABoolAVoidForTheSite(@Mktmp final Path temp) throws IOException {
        new Pruning(
            Collections.singletonList(
                PruningTest.dealphaed(
                    temp.resolve("yes.xmir"),
                    String.format("[] > yes%n  bool > @%n    left > [left right]%n"),
                    Collections.singletonMap("Φ.yes.φ.α0", "v🌵fork")
                )
            )
        ).exec(temp);
        MatcherAssert.assertThat(
            "the fork must have a void for the site right after its sides, but it doesnt",
            new XMLDocument(temp.resolve("1-planting/yes.xmir")).nodes(
                "//o[@as='v🌵fork']/o[@name='v🌵right']/following-sibling::o[1][@name='site🌵' and @base='∅']"
            ),
            Matchers.hasSize(1)
        );
    }

    @Test
    void givesNoIfASiteWhenAnotherObjectHasAnIf(@Mktmp final Path temp)
        throws IOException {
        new Pruning(
            new ListOf<>(
                PruningTest.dealphaed(
                    temp.resolve("pick.xmir"),
                    String.format("[c] > pick%n  c.if > @%n    1%n    2%n"),
                    new MapOf<String, String>(
                        new MapEntry<>("Φ.pick.φ.α0", "v🌵left"),
                        new MapEntry<>("Φ.pick.φ.α1", "v🌵right")
                    )
                ),
                PruningTest.parsed(
                    temp.resolve("gate.xmir"),
                    String.format("[] > gate%n  [left right] > if%n    left > @%n")
                )
            )
        ).exec(temp);
        MatcherAssert.assertThat(
            "no if may take a site when another object has an if, but one does",
            new XMLDocument(temp.resolve("1-planting/pick.xmir")).nodes("//o[@as='site🌵']"),
            Matchers.empty()
        );
    }

    private static List<List<String>> locs(final Path root, final String xpath) throws IOException {
        return new ListOf<>(
            new XMLDocument(root.resolve("foo/app.xmir")).xpath(xpath),
            new XMLDocument(root.resolve("bar/app.xmir")).xpath(xpath)
        );
    }

    private static Path app(final Path temp, final String pkg) throws IOException {
        return PruningTest.parsed(
            Files.createDirectories(temp.resolve(pkg)).resolve("app.xmir"),
            String.format("+package %s%n%n[] > app%n  \"%s\" > @%n", pkg, pkg)
        );
    }

    private static Path parsed(final Path file, final String program) throws IOException {
        return Files.write(
            file, new FixtureSyntax(program).parsed().toString().getBytes(StandardCharsets.UTF_8)
        );
    }

    private static Path dealphaed(
        final Path file, final String program, final Map<String, String> names
    ) throws IOException {
        return Files.write(
            file,
            new Dealphaed(new FixtureSyntax(program).parsed().toString(), names).value()
                .getBytes(StandardCharsets.UTF_8)
        );
    }
}
