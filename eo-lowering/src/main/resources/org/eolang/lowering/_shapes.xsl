<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_shapes" version="3.0">
  <!--
  Here we find the work of a helper inside the atom of another entry.
  phino enters every helper an entry uses, so the protocol of the entry
  spells out the arithmetic of the helper once for every use of it. The
  helper has an atom with a static method already. So an atom offers the
  shape of what it computes, which is a graph of operations over its
  inputs, and the atom of the entry, when some symbol of its own has the
  very same graph, calls that method. The operations are pure, so two
  equal graphs over equal inputs give equal data.
  -->
  <!--
  The symbol whose data a symbol only hands on, or the symbol itself. A
  symbol that dataizes an object is no such symbol, since the atom keeps
  what came out of it, and would dataize the object again without it.
  -->
  <xsl:function name="eo:sifted" as="xs:string" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="if (not(eo:constant($symbol)) and exists(key('eo:minted', $symbol, $eo:doc)) and eo:lambda($symbol) = ('L_bytes_as_bytes', 'L_dataized') and count(eo:operands($symbol)) = 1 and (eo:constant(eo:operands($symbol)) or eo:type(eo:operands($symbol)) != 'Phi')) then eo:sifted(eo:operands($symbol)) else $symbol"/>
  </xsl:function>
  <!--
  The node of the graph a symbol is: the bytes of a constant, a join of
  two symbols on a condition, or an operation over numbers, bools or
  bytes, with one "arg" for every symbol it takes. Nothing comes back for
  any other symbol, such as a void, a cut, a call of the system, or a
  slice with a fallback, since the graph does not say what it gives.
  -->
  <xsl:function name="eo:node" as="element(node)?" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="joined" select="key('eo:joined', $symbol, $eo:doc)[1][empty(@terminator)][not(eo:constant($symbol))]"/>
    <xsl:variable name="op" select="if (eo:constant($symbol) or exists($joined) or empty(key('eo:minted', $symbol, $eo:doc)) or map:contains($eo:voids, $symbol)) then () else eo:op($symbol)[matches(@λ, '^L_(number|bool|bytes)_')]"/>
    <xsl:variable name="args" select="if (exists($joined)) then (eo:condition($joined), eo:branch($joined, 'left'), eo:branch($joined, 'right')) else if (exists($op)) then eo:operands($symbol) else ()"/>
    <xsl:if test="eo:constant($symbol) or exists($joined) or exists($op[empty(@fallback) or eo:bound-fallback($symbol, string(@fallback)) = ''])">
      <node name="{$symbol}" λ="{if (eo:constant($symbol)) then upper-case(eo:bytes($symbol)) else if (exists($joined)) then 'joined' else $op/@λ}">
        <xsl:for-each select="$args">
          <arg>
            <xsl:value-of select="eo:sifted(.)"/>
          </arg>
        </xsl:for-each>
      </node>
    </xsl:if>
  </xsl:function>
  <!--
  The nodes of the graph that starts at these symbols, without the ones
  already there. The graph ends at the holes, where any symbol fits. A
  symbol with no node of its own is there with no operation.
  -->
  <xsl:function name="eo:graph" as="element(node)*">
    <xsl:param name="fresh" as="xs:string*"/>
    <xsl:param name="done" as="element(node)*"/>
    <xsl:param name="holes" as="xs:string*"/>
    <xsl:variable name="nodes" as="element(node)*">
      <xsl:for-each select="distinct-values($fresh)[not(. = $done/@name)]">
        <xsl:variable name="node" as="element(node)">
          <node name="{.}" λ="{if (. = $holes) then 'hole' else ''}"/>
        </xsl:variable>
        <xsl:sequence select="if (. = $holes) then $node else (eo:node(.), $node)[1]"/>
      </xsl:for-each>
    </xsl:variable>
    <xsl:sequence select="if (empty($nodes)) then $done else eo:graph($nodes/arg ! string(.), ($done, $nodes), $holes)"/>
  </xsl:function>
  <!--
  The shape of an entry that never comes back to itself, or nothing when
  its graph has a symbol with no node, or is so small that a call of a
  method saves nothing. The caller works all inputs out before the call,
  so every flow of the entry has to read each of them.
  -->
  <xsl:function name="eo:shape" as="element(shape)?">
    <xsl:param name="root" as="xs:string"/>
    <xsl:variable name="graph" select="eo:graph(eo:sifted($root), (), map:keys($eo:voids))"/>
    <xsl:variable name="inputs" select="sort($graph[@λ = 'hole']/@name ! string(.), (), eo:serial#1)"/>
    <xsl:if test="count($graph) gt $eo:large and exists($inputs) and empty($graph[@λ = '']) and (every $input in $inputs satisfies $input = eo:certain($root, ()))">
      <shape root="{eo:sifted($root)}" inputs="{string-join($inputs, ' ')}">
        <xsl:sequence select="$graph"/>
      </shape>
    </xsl:if>
  </xsl:function>
  <!--
  The shape of two levels of an entry that comes back to itself, or
  nothing when a level comes back to it in more than one place. The first
  level says how the entry is made of its next level, which is "next",
  and the second one says what the next level takes. The levels below, and
  the cut, are holes. The symbols a level comes back at are the "cuts".
  -->
  <xsl:function name="eo:spiral" as="element(shape)?">
    <xsl:param name="root" as="xs:string"/>
    <xsl:param name="capture" as="xs:string"/>
    <xsl:param name="inputs" as="xs:string*"/>
    <xsl:param name="cuts" as="xs:string*"/>
    <xsl:variable name="holes" select="($capture, $inputs)"/>
    <xsl:variable name="ends" select="$cuts ! eo:sifted(.)"/>
    <xsl:variable name="first" select="eo:graph(eo:sifted($root), (), ($holes, $ends))"/>
    <xsl:variable name="next" select="$first/@name[. = $ends] ! string(.)"/>
    <xsl:if test="count($next) = 1 and exists(eo:node($next))">
      <xsl:variable name="graph" select="eo:graph($next, $first[not(@name = $next)], ($holes, $ends[not(. = $next)]))"/>
      <xsl:if test="empty($graph[@λ = '']) and (every $hole in $holes satisfies $hole = $graph/@name)">
        <shape root="{eo:sifted($root)}" capture="{$capture}" inputs="{string-join($inputs, ' ')}" next="{$next}">
          <xsl:sequence select="$graph"/>
        </shape>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <!--
  The symbol of this entry that stands for every node of the shape, by the
  name of the node, when the graph of a symbol of this entry is that
  shape, or nothing. A node that is there already has to stand for the
  same symbol, or for one with the same graph.
  -->
  <xsl:function name="eo:fitted" as="map(xs:string, xs:string)?">
    <xsl:param name="closure" as="element(closure)"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:param name="found" as="map(xs:string, xs:string)?"/>
    <xsl:variable name="shape" select="$closure/shape"/>
    <xsl:variable name="node" select="$shape/node[@name = $name]"/>
    <xsl:variable name="own" select="if (exists($found) and $node/@λ != 'hole') then eo:node($symbol) else ()"/>
    <xsl:choose>
      <xsl:when test="empty($found)"/>
      <xsl:when test="map:contains($found, $name)">
        <xsl:sequence select="$found[eo:equal(.($name), $symbol)]"/>
      </xsl:when>
      <xsl:when test="$node/@λ = 'hole'">
        <xsl:sequence select="map:put($found, $name, $symbol)"/>
      </xsl:when>
      <xsl:when test="$own/@λ = $node/@λ and count($own/arg) = count($node/arg) and (not($name = $shape/@next) or eo:descending($closure, $symbol))">
        <xsl:sequence select="fold-left(1 to count($node/arg), map:put($found, $name, $symbol), function($state, $index) { eo:fitted($closure, string($node/arg[$index]), string($own/arg[$index]), $state) })"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!-- Whether two symbols have the same graph, down to the symbols with no node, which must be the same. -->
  <xsl:function name="eo:equal" as="xs:boolean" cache="yes">
    <xsl:param name="one" as="xs:string"/>
    <xsl:param name="two" as="xs:string"/>
    <xsl:variable name="left" select="if ($one = $two) then () else eo:node($one)"/>
    <xsl:variable name="right" select="if ($one = $two) then () else eo:node($two)"/>
    <xsl:sequence select="$one = $two or (exists($left) and $left/@λ = $right/@λ and count($left/arg) = count($right/arg) and (every $index in 1 to count($left/arg) satisfies eo:equal(string($left/arg[$index]), string($right/arg[$index]))))"/>
  </xsl:function>
  <!--
  Whether a symbol is the data of a copy of the helper, as "eo:dataized"
  tells, so that whatever is below that level is the recursion of the
  helper, however deep phino went before it cut the loop.
  -->
  <xsl:function name="eo:descending" as="xs:boolean">
    <xsl:param name="closure" as="element(closure)"/>
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="some $record in eo:dataized($symbol) ! eo:record(.) satisfies exists($record/@of) and empty($record/*[@attr = 'ρ']) and deep-equal(sort($record/* ! string(@attr)), sort(tokenize($closure/@arguments, ' '))) and eo:origin(string($record/@of)) = $closure/@locator"/>
  </xsl:function>
  <!-- The formation of the world a path of the protocol names, or an empty string. -->
  <xsl:function name="eo:origin" as="xs:string">
    <xsl:param name="path" as="xs:string"/>
    <xsl:variable name="names" select="tokenize($path, '\.')"/>
    <xsl:variable name="record" select="if ($names[1] = 'Φ' or count($names) gt 1) then () else eo:record($path)"/>
    <xsl:choose>
      <xsl:when test="$names[1] = 'Φ'">
        <xsl:sequence select="eo:unstubbed($path)"/>
      </xsl:when>
      <xsl:when test="count($names) gt 1">
        <xsl:sequence select="eo:origin(string-join($names[position() lt last()], '.')) || '.' || eo:spelled($names[last()])"/>
      </xsl:when>
      <xsl:when test="exists($record/@of) and empty($record/@λ)">
        <xsl:sequence select="eo:origin(string($record/@of))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="string(eo:prototype($record) ! eo:unstubbed(.))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The call of the static method of the helper whose shape a symbol has, or
  nothing. When a few helpers have that shape, the first one is called. A
  recursive helper gives a double and takes its capture through a supplier,
  and any other one gives bytes and takes bytes.
  -->
  <xsl:function name="eo:shaped" as="element()?">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="calls" as="element()*">
      <xsl:for-each select="$eo:closures[shape]">
        <xsl:variable name="shape" select="shape"/>
        <xsl:variable name="found" select="eo:fitted(., string($shape/@root), eo:sifted($symbol), map {})"/>
        <xsl:variable name="inputs" select="if (exists($found)) then tokenize($shape/@inputs, ' ') ! $found(.) else ()"/>
        <xsl:choose>
          <xsl:when test="empty($found)"/>
          <xsl:when test="exists($shape/@capture)">
            <helper class="{@class}" type="double">
              <supplier type="double">
                <xsl:sequence select="eo:value($found(string($shape/@capture)), 'double')"/>
              </supplier>
              <xsl:sequence select="$inputs ! eo:value(., 'double')"/>
            </helper>
          </xsl:when>
          <xsl:otherwise>
            <borrow method="{@class}.bytes" type="byte[]" asked="{@locator}">
              <xsl:sequence select="$inputs ! eo:value(., 'byte[]')"/>
            </borrow>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:for-each>
    </xsl:variable>
    <xsl:sequence select="$calls[1]"/>
  </xsl:function>
  <!--
  The atom whose bytes come from one static method over the bytes of its
  inputs, and the shape it offers to other atoms, or nothing when it is no
  such atom. The method is there only when some atom has asked for it, as
  the parameter "asked" says.
  -->
  <xsl:function name="eo:offered" as="element()*">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:variable name="root" select="distinct-values(map:keys($eo:leaves) ! eo:root($eo:leaves(.)))"/>
    <xsl:variable name="data" select="$tree/tree/main[count(*) = 1]/return/call[@java = 'new Data.ToPhi']/*[@type = 'byte[]']"/>
    <xsl:variable name="shape" select="if (count($root) = 1 and exists($data) and eo:nameless($locator)) then eo:shape($root) else ()"/>
    <xsl:variable name="inputs" select="tokenize($shape/@inputs, ' ')"/>
    <xsl:if test="exists($shape)">
      <xsl:variable name="bare" as="document-node()">
        <xsl:apply-templates select="$tree" mode="eo:bare"/>
      </xsl:variable>
      <xsl:variable name="placed" select="eo:placed(eo:alive($bare), ())"/>
      <xsl:if test="empty($placed/tree/slot) and empty($placed//(self | take | call | lazy))">
        <xsl:if test="$asked = 'true'">
          <java>
            <xsl:value-of select="eo:java('        return new Data.ToPhi(bytes' || eo:listed($inputs ! eo:call(.)) || ');&#10;', eo:kernel('static byte[] bytes', $inputs ! ('final byte[] ' || .), $placed/tree/main/*) || string-join($inputs ! eo:method(key('eo:slots', ., $tree), '    ')))"/>
          </java>
        </xsl:if>
        <closure locator="{eo:unstubbed($locator)}" class="{eo:class()}">
          <xsl:sequence select="$shape"/>
        </closure>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <!-- Whether the source gives a formation no name, so that only the object it is written in can use it. -->
  <xsl:function name="eo:nameless" as="xs:boolean">
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="matches($path, '\.a🌵[^.]+$')"/>
  </xsl:function>
  <!-- The tree of a static method, which takes its inputs as bytes and keeps every value in a local. -->
  <xsl:mode name="eo:bare" on-no-match="shallow-copy"/>
  <xsl:template match="slot | op" mode="eo:bare">
    <xsl:copy>
      <xsl:attribute name="bare" select="'true'"/>
      <xsl:apply-templates select="@* | node()" mode="#current"/>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="main/return/call" mode="eo:bare">
    <xsl:apply-templates select="*" mode="#current"/>
  </xsl:template>
  <xsl:template match="read[map:contains($eo:voids, @of)]" mode="eo:bare">
    <xsl:sequence select="eo:local(@of, 'byte[]')"/>
  </xsl:template>
</xsl:stylesheet>
