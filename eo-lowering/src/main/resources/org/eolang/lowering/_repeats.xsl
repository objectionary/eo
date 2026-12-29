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
  When the first test of a level ends the run without reading some input,
  as a counter that came to its limit does, the method cannot take that
  input at once. Then the test goes ahead of the method, as "eo:rotated"
  explains.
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
      <xsl:if test="exists($voids) and map:size($eo:inputs) = count($takes) and deep-equal($inputs ! $eo:inputs(.)[1], $takes) and (every $void in $voids satisfies $eo:inputs($void)[2] = 'number') and (every $next in $fresh/return/next satisfies count($next/*) = count($voids)) and eo:doubling($tree)">
        <xsl:variable name="kept" select="$takes[not(position() = $moving)]"/>
        <xsl:choose>
          <xsl:when test="every $void in $voids satisfies $void = eo:sure($whole/tree/main/*)">
            <xsl:sequence select="eo:looping($tree, $voids, $fresh, $kept)"/>
          </xsl:when>
          <xsl:when test="eo:rotating($whole, $voids, $fresh/@name ! string(.))">
            <xsl:sequence select="eo:rotated(eo:named(eo:unboxed($tree, $voids, $fresh)), $voids, $fresh/@name ! string(.), $kept)"/>
          </xsl:when>
        </xsl:choose>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <!-- The atom of such an entry over these voids, unless a level needs its own copy of the entry. -->
  <xsl:function name="eo:looping" as="element(java)?">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="calls" as="element(slot)*"/>
    <xsl:param name="kept" as="xs:string*"/>
    <xsl:variable name="level" select="eo:named(eo:unboxed($tree, $voids, $calls))"/>
    <xsl:variable name="placed" select="eo:placed($level, eo:common($level, $kept))"/>
    <xsl:if test="empty($placed//self[not(eo:unchanging(., $kept))]) and empty(eo:owned($placed, $kept))">
      <xsl:sequence select="eo:recurring($placed, $voids, $voids ! eo:cast(eo:object(.), 'Phi', 'double'))"/>
    </xsl:if>
  </xsl:function>
  <!--
  The side of the first fork of a level that ends the run, or nothing when
  a level starts with no fork, or when its test or both of its sides call
  the entry again. The calls are given by the names of their slots.
  -->
  <xsl:function name="eo:exit" as="element()?">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="calls" as="xs:string*"/>
    <xsl:variable name="looped" select="eo:spread($tree, (), $calls)"/>
    <xsl:variable name="ends" select="eo:forking($tree/tree/main/*)[not(test//read/@of = $looped)]/(left | right)[not(.//read/@of = $looped)]"/>
    <xsl:sequence select="$ends[count($ends) = 1]"/>
  </xsl:function>
  <!-- The fork a value comes from, through the slots that only hand it on, or nothing when it comes from no fork. -->
  <xsl:function name="eo:forking" as="element(fork)?">
    <xsl:param name="value" as="element()*"/>
    <xsl:choose>
      <xsl:when test="$value/self::fork">
        <xsl:sequence select="$value/self::fork"/>
      </xsl:when>
      <xsl:when test="$value/self::read">
        <xsl:sequence select="eo:forking(key('eo:slots', $value/@of, root($value))/*)"/>
      </xsl:when>
      <xsl:when test="$value/(self::return | self::call[@java = 'new Data.ToPhi'] | self::cast[not(@from = 'Phi')])">
        <xsl:sequence select="eo:forking($value/*)"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!-- The other side of the fork a side belongs to. -->
  <xsl:function name="eo:opposing" as="element()">
    <xsl:param name="side" as="element()"/>
    <xsl:sequence select="$side/../(left | right)[not(. is $side)]"/>
  </xsl:function>
  <!--
  Whether the first test of a level may go ahead of the method. Once the
  test let the run go on, a level must read every one of these voids for
  sure, and the test itself may be what reads it. What a call hands to the
  next level counts for nothing here, since the test of that level may end
  the run before anyone reads it.
  -->
  <xsl:function name="eo:rotating" as="xs:boolean">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="calls" as="xs:string*"/>
    <xsl:variable name="bare" select="eo:planting(($tree/tree/main, $tree/tree/slot[not(@name = $calls)], $calls ! eo:following(., ())))"/>
    <xsl:variable name="exit" select="eo:exit($bare, $calls)"/>
    <xsl:sequence select="exists($exit) and (every $void in $voids satisfies $void = (eo:sure($exit/../test), eo:sure(eo:opposing($exit)/*)))"/>
  </xsl:function>
  <!--
  The atom of such an entry, where the method holds a level without its
  first test, and whoever calls the method asks that test first: the
  lambda about the inputs of the atom, and every call about what it hands
  to the next level. So the method runs only when EO would read all of its
  parameters, and nobody computes an input of a level the test ends.
  -->
  <xsl:function name="eo:rotated" as="element(java)?">
    <xsl:param name="level" as="document-node()"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="calls" as="xs:string*"/>
    <xsl:param name="kept" as="xs:string*"/>
    <xsl:variable name="exit" select="eo:exit($level, $calls)"/>
    <xsl:variable name="mains" as="element(main)*">
      <main type="Phi">
        <return>
          <xsl:sequence select="eo:calling('new Data.ToPhi', eo:reading('𝜎0'))"/>
        </return>
      </main>
      <main type="double" name="number">
        <xsl:apply-templates select="eo:opposing($exit)/*" mode="eo:doubled"/>
      </main>
    </xsl:variable>
    <xsl:variable name="tree" select="eo:named(eo:planting(($mains, eo:asking($level, $exit, '𝜎0', $voids, $voids ! eo:cast(eo:object(.), 'Phi', 'double')), $level/tree/slot[not(@name = $calls)], $level/tree/slot[@name = $calls] ! eo:asking($level, $exit, @name, $voids, return/next/*))))"/>
    <xsl:variable name="placed" select="eo:placed($tree, eo:common($level, $kept))"/>
    <xsl:variable name="number" select="$placed/tree/main[@name]"/>
    <xsl:if test="empty($placed/tree/(slot | main[@name])//self[not(eo:unchanging(., $kept))]) and empty(eo:owned($placed, $kept))">
      <java>
        <xsl:value-of select="eo:java(eo:stated($placed/tree/main[not(@name)]/*, '        '), eo:kernel(if (exists($number//(read | self))) then 'private double number' else 'private static double number', $voids ! ('final double ' || .), $number/*) || string-join($placed/tree/slot ! eo:method(., '    '), ''))"/>
      </java>
    </xsl:if>
  </xsl:function>
  <!-- The read of a slot of a double. -->
  <xsl:function name="eo:reading" as="element(read)">
    <xsl:param name="slot" as="xs:string"/>
    <read of="{$slot}" type="double" params=""/>
  </xsl:function>
  <!--
  The slots that ask the first test of a level about these arguments, and
  then either end the run there or call the method. Every argument has a
  slot of its own, so that the test and the method share what it computes,
  and so has everything the test and the end of the run compute from them.
  -->
  <xsl:function name="eo:asking" as="element(slot)+">
    <xsl:param name="level" as="document-node()"/>
    <xsl:param name="exit" as="element()"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="args" as="element()*"/>
    <xsl:variable name="mark" select="'$' || substring-after($name, '𝜎')"/>
    <xsl:variable name="varying" select="eo:spread($level, (), $level/tree/slot[.//local[@void]]/@name ! string(.))"/>
    <xsl:variable name="copied" select="eo:touching($level, $exit/(. | ../test)//read/@of ! string(.), ())[. = $varying]"/>
    <xsl:variable name="end" as="element()">
      <xsl:apply-templates select="$exit/*" mode="eo:doubled"/>
    </xsl:variable>
    <xsl:variable name="fork" as="element(fork)">
      <fork>
        <xsl:sequence select="$exit/../test"/>
        <xsl:for-each select="$exit/../(left | right)">
          <xsl:copy>
            <xsl:sequence select="if (. is $exit) then $end else eo:following($name, $voids ! eo:void-of(.))/return"/>
          </xsl:copy>
        </xsl:for-each>
      </fork>
    </xsl:variable>
    <slot name="{$name}" type="double" params="">
      <xsl:apply-templates select="$fork" mode="eo:asking">
        <xsl:with-param name="mark" select="$mark" tunnel="yes"/>
        <xsl:with-param name="copied" select="$copied" tunnel="yes"/>
      </xsl:apply-templates>
    </slot>
    <xsl:for-each select="$voids">
      <xsl:variable name="at" select="position()"/>
      <slot name="{. || $mark}" type="double" params="">
        <return>
          <xsl:sequence select="$args[$at]"/>
        </return>
      </slot>
    </xsl:for-each>
    <xsl:for-each select="$level/tree/slot[@name = $copied]">
      <slot name="{@name || $mark}" type="{@type}" params="{@params}">
        <xsl:apply-templates select="*" mode="eo:asking">
          <xsl:with-param name="mark" select="$mark" tunnel="yes"/>
          <xsl:with-param name="copied" select="$copied" tunnel="yes"/>
        </xsl:apply-templates>
      </slot>
    </xsl:for-each>
  </xsl:function>
  <!-- The code of a level that reads the arguments of a call, and not the parameters of the method. -->
  <xsl:mode name="eo:asking" on-no-match="shallow-copy"/>
  <xsl:template match="local[@void]" mode="eo:asking">
    <xsl:param name="mark" as="xs:string" tunnel="yes"/>
    <xsl:sequence select="eo:reading(@name || $mark)"/>
  </xsl:template>
  <xsl:template match="read" mode="eo:asking">
    <xsl:param name="mark" as="xs:string" tunnel="yes"/>
    <xsl:param name="copied" as="xs:string*" tunnel="yes"/>
    <read of="{if (@of = $copied) then @of || $mark else @of}" type="{@type}" params="{@params}"/>
  </xsl:template>
  <!-- A block that returns its data as a double. -->
  <xsl:mode name="eo:doubled" on-no-match="shallow-copy"/>
  <xsl:template match="return" mode="eo:doubled">
    <return>
      <xsl:sequence select="eo:cast(*, */@type, 'double')"/>
    </return>
  </xsl:template>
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
