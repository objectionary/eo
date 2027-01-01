<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_levels" version="3.0">
  <!--
  Here we write the atom of an entry whose run comes back to the entry
  itself, one level deeper. When a level needs only numbers, a level is
  one call of a method over doubles. Otherwise the atom computes every
  level in a "Level" of its own, an inner class.
  -->
  <!--
  The atom of such an entry, where every level is a "Level", and not a
  copy of the entry that EO dataizes, whose atom would compute all of it
  again. The "Level" holds the copy of the entry at that level. The slots
  that read what the copy holds belong to the level, which keeps what they
  compute for itself. Every other slot reads nothing but the "ρ" of the
  copy, which is the same object at every level, so the atom keeps what it
  computes once for all of them. A level holds one level only, since the
  tree is the one "eo:shallow" gives, and not every level phino entered.
  -->
  <xsl:function name="eo:leveled" as="element(java)">
    <xsl:param name="level" as="document-node()"/>
    <xsl:variable name="placed" select="eo:placed($level, (eo:common($level, 'ρ'), eo:costly($level)))"/>
    <xsl:variable name="own" select="eo:owned($placed, 'ρ')"/>
    <xsl:variable name="inner" as="document-node()">
      <xsl:apply-templates select="$placed" mode="eo:inner">
        <xsl:with-param name="own" select="$own" tunnel="yes"/>
      </xsl:apply-templates>
    </xsl:variable>
    <java>
      <xsl:value-of select="eo:java('        return ' || eo:printed(eo:next($eo:self)) || ';&#10;', string-join($placed/tree/slot[not(@name = $own)] ! eo:method(., '    '), '') || '&#10;    private final class Level {&#10;        private final Phi copy;&#10;&#10;        Level(final Phi copy) {&#10;            this.copy = copy;&#10;        }&#10;&#10;        Phi lambda() {&#10;' || eo:stated($inner/tree/main/*, '            ') || '        }&#10;' || string-join($inner/tree/slot[@name = $own] ! eo:method(., '        '), '') || '    }&#10;')"/>
    </java>
  </xsl:function>
  <!--
  The tree where every symbol that is the data of the entry one level
  deeper, as "eo:dataized" tells, is dataized off a new level. phino enters
  the entry a few times before it cuts the loop, so without this the tree
  computes all these levels in one. The cut may stand for something inside
  the last of these levels, such as an operand of it, and not for that
  level itself, so the levels are found here, and not by the cut. A symbol
  whose level the atom cannot build is computed the way the protocol says.
  -->
  <xsl:function name="eo:shallow" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:variable name="deeper" as="element(slot)*">
      <xsl:for-each select="$tree/tree/slot[@type = ('double', 'boolean', 'byte[]')]">
        <xsl:variable name="slot" select="."/>
        <xsl:for-each select="eo:dataized(@name)[eo:again(eo:record(.))][1]">
          <xsl:try>
            <xsl:variable name="next" select="eo:next(eo:computed(., 'The next level of the entry ' || $number))"/>
            <xsl:if test="count(($next, eo:records($next, ()))/descendant-or-self::*) gt 0">
              <slot name="{$slot/@name}" type="{$slot/@type}" params="">
                <return>
                  <xsl:sequence select="if ($slot/@type = 'boolean') then eo:cast(eo:cast($next, 'Phi', 'byte[]'), 'byte[]', 'boolean') else eo:cast($next, 'Phi', $slot/@type)"/>
                </return>
              </slot>
            </xsl:if>
            <xsl:catch errors="eo:taint"/>
          </xsl:try>
        </xsl:for-each>
      </xsl:for-each>
    </xsl:variable>
    <xsl:sequence select="eo:named(eo:planting(($tree/tree/main, $tree/tree/slot[not(@name = $deeper/@name)], $deeper, eo:records($deeper, $tree/tree/slot/@name ! string(.)))))"/>
  </xsl:function>
  <!-- The code of a level: it reads its own copy, and asks the atom for what all levels share. -->
  <xsl:mode name="eo:inner" on-no-match="shallow-copy"/>
  <xsl:template match="self" mode="eo:inner">
    <copy type="Phi"/>
  </xsl:template>
  <xsl:template match="read" mode="eo:inner">
    <xsl:param name="own" as="xs:string*" tunnel="yes"/>
    <read>
      <xsl:if test="not(@of = $own)">
        <xsl:attribute name="outer" select="'true'"/>
      </xsl:if>
      <xsl:sequence select="@*"/>
    </read>
  </xsl:template>
  <!-- Whether the entry is read only to take one of the attributes that are the same at every level, such as its "ρ". -->
  <xsl:function name="eo:unchanging" as="xs:boolean">
    <xsl:param name="self" as="element(self)"/>
    <xsl:param name="kept" as="xs:string*"/>
    <xsl:sequence select="exists($self/parent::take[@name = $kept])"/>
  </xsl:function>
  <!--
  The slots that vary between levels: the ones that read the copy of the
  entry, for more than the attributes that are the same at every level, or
  a double of a level, and every slot that reads one of them.
  -->
  <xsl:function name="eo:owned" as="xs:string*">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="kept" as="xs:string*"/>
    <xsl:sequence select="eo:spread($tree, (), $tree/tree/slot[.//self[not(eo:unchanging(., $kept))] or .//local[@void] or .//next]/@name ! string(.))"/>
  </xsl:function>
  <xsl:function name="eo:spread" as="xs:string*">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="marked" as="xs:string*"/>
    <xsl:param name="fresh" as="xs:string*"/>
    <xsl:variable name="next" select="distinct-values(key('eo:reading', $fresh, $tree)/ancestor::slot/@name)[not(. = ($marked, $fresh))]"/>
    <xsl:sequence select="if (empty($fresh)) then $marked else eo:spread($tree, ($marked, $fresh), $next)"/>
  </xsl:function>
  <!--
  The slots all levels share and a level reads right away, which the atom
  has to compute once for all of them, and so not in a local of a level. A
  shared slot that only another shared slot reads may be a local there, and
  arithmetic over constants may be written into a level, since it costs
  nothing.
  -->
  <xsl:function name="eo:common" as="xs:string*">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="kept" as="xs:string*"/>
    <xsl:variable name="own" select="eo:owned($tree, $kept)"/>
    <xsl:variable name="marked" select="eo:planting(($tree/tree/main, $tree/tree/slot ! eo:marked(., ())))"/>
    <xsl:sequence select="$marked/tree/slot[not(@name = $own)][exists(key('eo:reading', @name, $marked)/(ancestor::main | ancestor::slot[@name = $own]))][not(eo:pure(.))]/@name ! string(.)"/>
  </xsl:function>
  <!--
  The atom of such an entry, where every level is a call of one method
  over the doubles of its voids, or nothing when no such method can
  compute what the atom computes. The atom builds no copy and no number
  for any level then, and no object for what a level gives. That holds
  when every void of the entry, as "eo:own" finds them, is a number the
  entry binds and every continuing flow dataizes, every cut
  that comes back to the entry is dataized by every reader, and every flow
  returns a number. The method takes the double of every void, as
  "eo:figure" reads the argument the cut binds to it. phino enters the
  entry a few times before it cuts the loop, so a symbol that is the data
  of the next level, as "eo:dataized" tells, is a call of the method too,
  and the method holds one level and not every level phino entered. One
  such symbol is enough, since phino may cut the loop at an operand inside
  a level, and then no cut comes back to the entry.
  When all a level needs from the atom is one double, the method is static
  and takes it as a "capture", so that the atom of the parent, which often
  has that double already, may call the method too, as "eo:linked" does.
  One such method takes the double itself, and another one takes a supplier
  of it, since a level that ends the recursion may never read it.
  -->
  <xsl:function name="eo:flat" as="element()*">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:variable name="voids" select="eo:own()"/>
    <xsl:variable name="looped" select="$tree/tree/slot[.//next]/@name ! string(.)"/>
    <xsl:variable name="cuts" select="($looped, $tree/tree/slot[@type = 'double'][not(@name = $looped)][exists(eo:dataized(@name)[eo:again(eo:record(.))])]/@name ! string(.))"/>
    <xsl:if test="eo:numeric-voids($voids) and exists($cuts) and (every $read in key('eo:reading', $looped, $tree) satisfies exists($read/parent::cast[@to = ('double', 'byte[]')])) and eo:doubling($tree)">
      <xsl:variable name="level" select="eo:named(eo:unboxed($tree, $voids, $cuts ! eo:following(., eo:passing(., $voids))))"/>
      <xsl:variable name="certain" select="eo:certain(if (map:contains($eo:nodes, '')) then $eo:nodes('') else map:keys($eo:leaves) ! eo:root($eo:leaves(.)), ())"/>
      <xsl:choose>
        <xsl:when test="every $void in $voids satisfies $void = $certain">
          <xsl:sequence select="eo:steady($level, $voids, $cuts)"/>
        </xsl:when>
        <xsl:when test="eo:rotating($tree, $voids, $cuts)">
          <xsl:try>
            <xsl:if test="exists(eo:exit($level, $cuts)) and (every $next in $level/tree/slot[@name = $cuts]/return/next satisfies count($next/*) = count($voids))">
              <xsl:sequence select="eo:rotated($level, $voids, $cuts, 'ρ')"/>
            </xsl:if>
            <xsl:catch errors="eo:taint"/>
          </xsl:try>
        </xsl:when>
      </xsl:choose>
    </xsl:if>
  </xsl:function>
  <!-- The atom of a level whose inputs are read on every path. -->
  <xsl:function name="eo:steady" as="element()*">
    <xsl:param name="level" as="document-node()"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="cuts" as="xs:string*"/>
    <xsl:variable name="common" select="eo:common($level, 'ρ')"/>
    <xsl:variable name="placed" select="eo:placed($level, $common)"/>
    <xsl:if test="empty($placed//self[not(eo:unchanging(., 'ρ'))]) and empty(eo:owned($placed, 'ρ'))">
      <xsl:variable name="capture" select="$placed/tree/main//read"/>
      <xsl:variable name="signature" select="$placed/tree/slot[@name = $capture/@of][count(distinct-values($capture/@of)) = 1][@type = 'double' or (every $read in $capture satisfies exists($read/parent::cast[@from = 'byte[]'][@to = 'double']))][count($voids) = 1][empty($placed/tree/main//(take | self))] ! eo:signature(@name, 'ρ.')"/>
      <xsl:variable name="args" select="$voids ! eo:cast(eo:object(.), 'Phi', 'double')"/>
      <xsl:sequence select="if (exists($signature)) then eo:captured($level, $placed, $common, $signature, $voids, $args, $cuts) else eo:recurring($placed, $voids, $args)"/>
    </xsl:if>
  </xsl:function>
  <!-- Whether every flow returns a number the atom computes, and the atom keeps no record of a call. -->
  <xsl:function name="eo:doubling" as="xs:boolean">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:sequence select="eo:numbered() and (every $return in $tree/tree/main//return satisfies exists($return/call[@java = 'new Data.ToPhi']/*[@type = ('double', 'byte[]')])) and empty($tree/tree/main/let)"/>
  </xsl:function>
  <!-- The slot of a symbol that is the double the next level gives for these doubles. -->
  <xsl:function name="eo:following" as="element(slot)">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:param name="args" as="element()*"/>
    <slot name="{$symbol}" type="double" params="">
      <return>
        <next static="true" type="double">
          <xsl:sequence select="$args"/>
        </next>
      </return>
    </slot>
  </xsl:function>
  <!-- The atom whose levels are calls of one private method over doubles. -->
  <xsl:function name="eo:recurring" as="element(java)">
    <xsl:param name="placed" as="document-node()"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="args" as="element()*"/>
    <java>
      <xsl:value-of select="eo:java('        return new Data.ToPhi(number' || eo:listed($args) || ');&#10;', eo:kernel(if (exists($placed/tree/main//(read | self))) then 'private double number' else 'private static double number', $voids ! ('final double ' || .), $placed/tree/main/*) || string-join($placed/tree/slot ! eo:method(., '    '), ''))"/>
    </java>
  </xsl:function>
  <!--
  The atom whose levels are calls of a static method that takes a capture.
  The method of the capture keeps what it computed, unless a run of the
  atom asks for it only once, as "eo:asked-once" tells. A capture the atom
  of the parent lends, as "eo:indebted" finds, needs no method at all when
  it is asked for once, since it is one call.
  -->
  <xsl:function name="eo:captured" as="element()+">
    <xsl:param name="level" as="document-node()"/>
    <xsl:param name="placed" as="document-node()"/>
    <xsl:param name="common" as="xs:string*"/>
    <xsl:param name="signature" as="xs:string"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="args" as="element()*"/>
    <xsl:param name="cuts" as="xs:string*"/>
    <xsl:variable name="capture" select="string(($placed/tree/main//read/@of)[1])"/>
    <xsl:variable name="supplied" select="eo:placed(eo:capturing($level, $capture, true()), $common[. != $capture])"/>
    <xsl:variable name="given" select="eo:placed(eo:capturing($level, $capture, false()), $common[. != $capture])"/>
    <xsl:if test="exists(($supplied, $given)/tree/slot)">
      <xsl:sequence select="eo:taint('recursion', 'The recursion of the entry ' || $number || ' reads ' || ($supplied, $given)/tree/slot[1]/@name[1] || ' of the atom from a static method')"/>
    </xsl:if>
    <xsl:variable name="home" select="eo:placed(eo:indebted($level, $capture, $signature), $common)"/>
    <xsl:variable name="once" select="$home/tree/slot[@name = $capture][eo:asked-once(., $supplied)]"/>
    <xsl:variable name="direct" select="$once/return/borrow"/>
    <xsl:variable name="supplier" as="element()">
      <supplier type="double">
        <xsl:sequence select="if (exists($direct)) then $direct else head($home/tree/main//read ! (parent::cast[@from = 'byte[]'], .)[1])"/>
      </supplier>
    </xsl:variable>
    <java>
      <xsl:value-of select="eo:java('        return new Data.ToPhi(number' || eo:listed(($supplier, $args)) || ');&#10;', eo:kernel('static double number', ('final java.util.function.DoubleSupplier capture', $voids ! ('final double ' || .)), $supplied/tree/main/*) || eo:kernel('static double number', ('final double capture', $voids ! ('final double ' || .)), $given/tree/main/*) || string-join($home/tree/slot[not(@name = $capture and exists($direct))] ! eo:method(., '    ', not(. is $once)), ''))"/>
    </java>
    <closure name="{tokenize($locator, '\.')[last()]}" class="{eo:class()}" signature="{$signature}" arguments="{string-join($voids ! $eo:voids(.)[1], ' ')}" locator="{eo:unstubbed($locator)}">
      <xsl:for-each select="distinct-values(map:keys($eo:leaves) ! eo:root($eo:leaves(.)))[last() = 1][eo:nameless($locator)]">
        <xsl:sequence select="eo:spiral(., $capture, $voids, $cuts)"/>
      </xsl:for-each>
    </closure>
  </xsl:function>
  <!--
  Whether a run of the atom asks for the capture only once and pays only
  for arithmetic when it does. That holds when no other slot reads the
  capture, when it dataizes nothing itself, and when a level asks the
  supplier in one place and never hands the supplier to the next level,
  which would ask it again.
  -->
  <xsl:function name="eo:asked-once" as="xs:boolean">
    <xsl:param name="capture" as="element(slot)"/>
    <xsl:param name="supplied" as="document-node()"/>
    <xsl:sequence select="empty(key('eo:reading', $capture/@name, root($capture))/ancestor::slot) and not($capture/@name = eo:costly(root($capture))) and count($supplied/tree/main//pull) = 1 and empty($supplied/tree/main//next/local[@name = 'capture'])"/>
  </xsl:function>
  <!-- The tree of a level that reads its capture off a parameter, a supplier or a double. -->
  <xsl:function name="eo:capturing" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="capture" as="xs:string"/>
    <xsl:param name="lazy" as="xs:boolean"/>
    <xsl:variable name="next" as="document-node()">
      <xsl:apply-templates select="$tree" mode="eo:capturing">
        <xsl:with-param name="capture" select="$capture" tunnel="yes"/>
        <xsl:with-param name="lazy" select="$lazy" tunnel="yes"/>
      </xsl:apply-templates>
    </xsl:variable>
    <xsl:sequence select="eo:alive($next)"/>
  </xsl:function>
  <xsl:mode name="eo:capturing" on-no-match="shallow-copy"/>
  <xsl:template match="slot" mode="eo:capturing">
    <xsl:param name="capture" as="xs:string" tunnel="yes"/>
    <xsl:choose>
      <xsl:when test="@name = $capture">
        <slot name="{@name}" type="double" params="">
          <return>
            <pull type="double"/>
          </return>
        </slot>
      </xsl:when>
      <xsl:otherwise>
        <xsl:next-match/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <xsl:template match="read" mode="eo:capturing">
    <xsl:param name="capture" as="xs:string" tunnel="yes"/>
    <xsl:param name="lazy" as="xs:boolean" tunnel="yes"/>
    <xsl:sequence select="if (@of = $capture and not($lazy)) then eo:local('capture', 'double') else ."/>
  </xsl:template>
  <xsl:template match="cast[@from = 'byte[]'][@to = 'double'][read]" mode="eo:capturing">
    <xsl:param name="capture" as="xs:string" tunnel="yes"/>
    <xsl:param name="lazy" as="xs:boolean" tunnel="yes"/>
    <xsl:choose>
      <xsl:when test="read/@of = $capture and $lazy">
        <read of="{$capture}" type="double" params=""/>
      </xsl:when>
      <xsl:when test="read/@of = $capture">
        <xsl:sequence select="eo:local('capture', 'double')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:next-match/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <xsl:template match="next" mode="eo:capturing">
    <xsl:param name="capture" as="xs:string" tunnel="yes"/>
    <next>
      <xsl:sequence select="@*"/>
      <supplied of="{$capture}" type="double"/>
      <xsl:apply-templates select="*" mode="#current"/>
    </next>
  </xsl:template>
  <!-- A method of doubles that gives a double, starting with an empty line. -->
  <xsl:function name="eo:kernel" as="xs:string">
    <xsl:param name="signature" as="xs:string"/>
    <xsl:param name="params" as="xs:string*"/>
    <xsl:param name="statements" as="element()*"/>
    <xsl:sequence select="'&#10;    ' || $signature || '(' || string-join($params, ', ') || ') {&#10;' || eo:stated($statements, '        ') || '    }&#10;'"/>
  </xsl:function>
  <!--
  The tree of a level that holds its voids as doubles, named after their
  symbols, and gives its data back as a double. A void dataized is that
  double, a cut dataized is the double the next level gives, as its slot
  here computes it, and what the main returns is a double and not an
  object.
  -->
  <xsl:function name="eo:unboxed" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="cuts" as="element(slot)*"/>
    <xsl:variable name="whole" select="eo:planting(($tree/tree/main, $tree/tree/slot[not(@name = $cuts/@name)], $cuts, eo:records($cuts, $tree/tree/slot/@name ! string(.))))"/>
    <xsl:apply-templates select="$whole" mode="eo:unboxed">
      <xsl:with-param name="voids" select="$voids" tunnel="yes"/>
      <xsl:with-param name="cuts" select="$cuts/@name ! string(.)" tunnel="yes"/>
      <xsl:with-param name="bare" select="true()" tunnel="yes"/>
    </xsl:apply-templates>
  </xsl:function>
  <xsl:mode name="eo:unboxed" on-no-match="shallow-copy"/>
  <xsl:template match="main//return" mode="eo:unboxed">
    <xsl:param name="bare" as="xs:boolean" select="false()" tunnel="yes"/>
    <xsl:variable name="value" as="element()">
      <xsl:apply-templates select="if ($bare) then call/* else *" mode="#current"/>
    </xsl:variable>
    <return>
      <xsl:sequence select="if ($bare) then eo:cast($value, call/*/@type, 'double') else $value"/>
    </return>
  </xsl:template>
  <xsl:template match="read" mode="eo:unboxed">
    <xsl:param name="voids" as="xs:string*" tunnel="yes"/>
    <xsl:param name="cuts" as="xs:string*" tunnel="yes"/>
    <xsl:variable name="cut" as="element(read)">
      <read of="{@of}" type="double" params=""/>
    </xsl:variable>
    <xsl:sequence select="if (@of = $voids) then eo:cast(eo:void-of(@of), 'double', 'byte[]') else if (@of = $cuts) then eo:cast($cut, 'double', @type) else ."/>
  </xsl:template>
  <xsl:template match="cast" mode="eo:unboxed">
    <xsl:param name="voids" as="xs:string*" tunnel="yes"/>
    <xsl:param name="cuts" as="xs:string*" tunnel="yes"/>
    <xsl:variable name="object" select="*"/>
    <xsl:variable name="void" select="if (@from = 'Phi') then $voids[deep-equal(eo:object(.), $object)] else ()"/>
    <xsl:choose>
      <xsl:when test="exists($void)">
        <xsl:sequence select="eo:cast(eo:void-of($void[1]), 'double', @to)"/>
      </xsl:when>
      <xsl:when test="read/@of = $cuts">
        <xsl:variable name="cut" as="element(read)">
          <read of="{read/@of}" type="double" params=""/>
        </xsl:variable>
        <xsl:sequence select="eo:cast($cut, 'double', @to)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="value" as="element()">
          <xsl:apply-templates select="*" mode="#current"/>
        </xsl:variable>
        <xsl:sequence select="eo:cast($value, @from, @to)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <!-- The double of a void a level takes. -->
  <xsl:function name="eo:void-of" as="element(local)">
    <xsl:param name="void" as="xs:string"/>
    <local name="{$void}" type="double" void="true"/>
  </xsl:function>
  <!--
  The voids of the entry a level reads off its copy, which are all of
  them but the ones whose path starts at "ρ", since those are the same at
  every level, in the order phino minted them.
  -->
  <xsl:function name="eo:own" as="xs:string*">
    <xsl:sequence select="sort(map:keys($eo:voids)[tokenize($eo:voids(.)[1], '\.')[1] != 'ρ'], (), eo:serial#1)"/>
  </xsl:function>
  <!-- Whether the entry binds exactly these numeric attributes directly on itself. -->
  <xsl:function name="eo:numeric-voids" as="xs:boolean">
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:sequence select="(every $void in $voids satisfies $eo:voids($void)[2] = 'number' and not(contains($eo:voids($void)[1], '.'))) and deep-equal(sort($voids ! $eo:voids(.)[1]), sort(eo:binds($eo:entry ! eo:record(.))/@attr ! string(.)))"/>
  </xsl:function>
  <!--
  The symbols these ones read for sure, and the ones those read for sure
  in turn, again and again, until no new one comes. A minted symbol reads
  what "eo:needed" gives, and a joined symbol reads its condition, but
  only one of its branches, which may be either.
  -->
  <xsl:function name="eo:certain" as="xs:string*">
    <xsl:param name="fresh" as="xs:string*"/>
    <xsl:param name="seen" as="xs:string*"/>
    <xsl:variable name="next" select="distinct-values($fresh ! (if (exists(key('eo:joined', ., $eo:doc))) then eo:condition(key('eo:joined', ., $eo:doc)[1]) else if (exists(key('eo:minted', ., $eo:doc))) then eo:needed(.) else ()))[not(eo:constant(.))][not(. = ($seen, $fresh))]"/>
    <xsl:sequence select="if (empty($next)) then ($seen, $fresh) else eo:certain($next, ($seen, $fresh))"/>
  </xsl:function>
  <!--
  The operands a minted symbol reads for sure: only the first one of an
  "and" or an "or", since the first may decide alone, and all of them of
  any other operation.
  -->
  <xsl:function name="eo:needed" as="xs:string*">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="eo:operands($symbol)[position() = 1 or not(eo:lambda($symbol) = $eo:choices)]"/>
  </xsl:function>
  <!--
  Whether the body of the entry is a number, as the protocol names the
  object around its data, or, when it names none, as the tables of
  "eo:infer" say, so that every flow returns its data as a double.
  -->
  <xsl:function name="eo:numbered" as="xs:boolean">
    <xsl:sequence select="if (exists($eo:around)) then $eo:around = 'Φ.number' else (exists(eo:returns($locator)) and (every $type in eo:returns($locator) satisfies $type = 'Φ.number'))"/>
  </xsl:function>
  <!--
  The doubles a cut hands to the next level, one for every void, in the
  order of the voids: the argument the copy of the cut binds to that void,
  as "eo:figure" reads it, or dataized, when it is no meta.
  -->
  <xsl:function name="eo:passing" as="element()*">
    <xsl:param name="cut" as="xs:string"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:variable name="binds" select="eo:binds((key('eo:deferred', $cut, $eo:doc)[1] ! eo:repeated(.), (eo:dataized($cut) ! eo:record(.))[eo:again(.)])[1])"/>
    <xsl:variable name="prefix" select="concat('The looped symbol ', $cut, ' of the entry ', $number)"/>
    <xsl:sequence select="for $void in $voids return $binds[@attr = $eo:voids($void)[1]] ! (if (self::meta) then eo:figure(normalize-space(.), $prefix, true()) else eo:cast(eo:bound(., $prefix), 'Phi', 'double'))"/>
  </xsl:function>
</xsl:stylesheet>
