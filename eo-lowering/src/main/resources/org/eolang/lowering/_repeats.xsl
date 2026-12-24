<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_repeats" version="3.0">
  <!--
  Here we write the atom of an entry whose own stub fires inside its body.
  phino never enters a formation that has a stub, so it cuts no loop there,
  and a recursion looks like a call of any other stub. The λ that minted
  the symbol tells that the call is the entry itself, one level deeper.
  -->
  <!-- The λ the planting gave the stub of the formation of this entry, or nothing when it has no stub. -->
  <xsl:function name="eo:own-lambda" as="xs:string?" cache="yes">
    <xsl:variable name="found" select="(if (unparsed-text-available($stubs)) then unparsed-text-lines($stubs) else ())[tokenize(., '&#9;')[2] = $locator] ! tokenize(., '&#9;')[1]"/>
    <xsl:sequence select="$found[count($found) = 1]"/>
  </xsl:function>
  <!--
  The atom of such an entry, where every level is a call of one method
  over doubles, or nothing when no such method can compute what the atom
  computes. The atom builds no copy of the entry and no number for any
  level then. An input every call hands on as it is stays the same at
  every level, so the method reads it off the atom, once, and only when a
  level needs it. Any other input is a parameter of the method. It must be
  a number that every path to the end of a level reads, since the method
  gets it already computed, while EO computes it only when it is read. A
  call reads its arguments too: when every other path reads an input, a
  run that ends has read it at its last level.
  -->
  <xsl:function name="eo:repeating" as="element(java)?">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:variable name="calls" select="$tree/tree/slot[exists(key('eo:minted', @name, $eo:doc))][eo:lambda(@name) = eo:own-lambda()]"/>
    <xsl:if test="exists($calls)">
      <xsl:variable name="takes" select="subsequence($eo:stubs(eo:own-lambda()), 2) ! substring-before(., ':')"/>
      <xsl:variable name="inputs" select="for $take in $takes return map:keys($eo:inputs)[$eo:inputs(.)[1] = $take]"/>
      <xsl:variable name="moving" select="for $at in 1 to count($takes) return $at[some $call in $calls satisfies not(eo:operands($call/@name)[$at] = $inputs[$at])]"/>
      <xsl:variable name="voids" select="$inputs[position() = $moving]"/>
      <xsl:variable name="fresh" select="$calls ! eo:following(@name, for $at in $moving return eo:given(., $takes[$at]))"/>
      <xsl:variable name="whole" select="eo:planting(($tree/tree/main, $tree/tree/slot[not(@name = $calls/@name)], $fresh))"/>
      <xsl:if test="exists($voids) and map:size($eo:inputs) = count($takes) and deep-equal($inputs ! $eo:inputs(.)[1], $takes) and (every $void in $voids satisfies $eo:inputs($void)[2] = 'number') and (every $next in $fresh/return/next satisfies count($next/*) = count($voids)) and eo:doubling($tree) and (every $void in $voids satisfies $void = eo:sure($whole/tree/main/*))">
        <xsl:sequence select="eo:looping($tree, $voids, $fresh, $takes[not(position() = $moving)])"/>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <!-- The atom of such an entry over these voids, unless a level needs its own copy of the entry. -->
  <xsl:function name="eo:looping" as="element(java)?">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="calls" as="element(slot)*"/>
    <xsl:param name="kept" as="xs:string*"/>
    <xsl:variable name="level" select="eo:named(eo:unboxed(eo:unheld($tree), $voids, $calls))"/>
    <xsl:variable name="placed" select="eo:placed($level, eo:common($level, $kept))"/>
    <xsl:if test="empty($placed//self[not(eo:unchanging(., $kept))]) and empty(eo:owned($placed, $kept))">
      <xsl:sequence select="eo:recurring($placed, $voids, $voids ! eo:cast(eo:object(.), 'Phi', 'double'))"/>
    </xsl:if>
  </xsl:function>
  <!--
  The tree where eight constant bytes a slot holds in a local stand right
  where the slot reads them. A slot with a local of its own needs a method,
  and no method of the atom can read the doubles of a level, while bytes
  this short are cheap to write twice.
  -->
  <xsl:function name="eo:unheld" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:apply-templates select="$tree" mode="eo:unheld"/>
  </xsl:function>
  <xsl:mode name="eo:unheld" on-no-match="shallow-copy"/>
  <xsl:template match="slot/let[eo:brief(.)]" mode="eo:unheld"/>
  <xsl:template match="slot//local" mode="eo:unheld">
    <xsl:sequence select="(ancestor::slot/let[@name = current()/@name][eo:brief(.)]/const, .)[1]"/>
  </xsl:template>
  <!-- Whether a local holds eight constant bytes. -->
  <xsl:function name="eo:brief" as="xs:boolean">
    <xsl:param name="let" as="element(let)"/>
    <xsl:sequence select="exists($let/const[matches(@bytes, '^([0-9A-F]{2}-){7}[0-9A-F]{2}$')])"/>
  </xsl:function>
  <!--
  The double a call of the stub of the entry binds to one input, or
  nothing when the call binds no number to it. The slot of the call holds
  the object "eo:stubbed" builds, which takes the entry off its "ρ", or
  binds the input to a number of that double.
  -->
  <xsl:function name="eo:given" as="element()?">
    <xsl:param name="call" as="element(slot)"/>
    <xsl:param name="input" as="xs:string"/>
    <xsl:variable name="bound" select="if ($input = 'ρ') then ($call//take)[1]/* else $call//call[@java = 'new Bind'][raw = string(eo:quoted(eo:unveiled($input)))]/*[2]"/>
    <xsl:sequence select="($bound/self::lazy/*, $bound)[1]/self::call[@java = 'new Data.ToPhi']/*[@type = 'double']"/>
  </xsl:function>
</xsl:stylesheet>
