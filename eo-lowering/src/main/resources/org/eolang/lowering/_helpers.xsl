<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_helpers" version="3.0">
  <!--
  Here we call the static methods other atoms have, and give an atom of
  "number" a static method of its own. Both take doubles and give a
  double, so no object is built on the way.
  -->
  <!--
  The tree where a cut that applies a recursive child of the parent of the
  entry, as "eo:helped" finds it, is a call of the static method of that
  child, and gives a double. Only a cut every reader dataizes is changed.
  A symbol that is the data of such an application, as "eo:dataized"
  tells, is the same call, though phino entered the child and worked out a
  few levels of it, so the atom holds none of those levels.
  -->
  <xsl:function name="eo:linked" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:variable name="names" select="$tree/tree/slot/@name ! string(.)"/>
    <xsl:variable name="linked" as="element(slot)*">
      <xsl:for-each select="$names[exists($eo:closures)]">
        <xsl:variable name="reads" select="key('eo:reading', ., $tree)"/>
        <xsl:variable name="metas" select="(key('eo:deferred', ., $eo:doc)[1][self::looped][@by = 'dataize'][matches(string(@dispatch), '^(φ(\.φ)*)?$')]/@object ! string(.), eo:dataized(.))"/>
        <xsl:variable name="helped" select="if (every $read in $reads satisfies exists($read[ancestor::slot][@type = 'double' or parent::cast[@to = ('double', 'byte[]')]])) then ($metas ! eo:helped(., $names))[1] else ()"/>
        <xsl:variable name="call" select="($helped, eo:shaped(.)[@type = key('eo:slots', current(), $tree)/@type])[1]"/>
        <xsl:if test="exists($call)">
          <slot name="{.}" type="{$call/@type}" params="">
            <return>
              <xsl:sequence select="$call"/>
            </return>
          </slot>
        </xsl:if>
      </xsl:for-each>
    </xsl:variable>
    <xsl:choose>
      <xsl:when test="empty($linked)">
        <xsl:sequence select="$tree"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="whole" select="eo:planting(($tree/tree/main, $tree/tree/slot[not(@name = $linked/@name)], $linked, eo:records($linked, $names)))"/>
        <xsl:apply-templates select="$whole" mode="eo:unboxed">
          <xsl:with-param name="voids" select="()" tunnel="yes"/>
          <xsl:with-param name="cuts" select="$linked[@type = 'double']/@name ! string(.)" tunnel="yes"/>
        </xsl:apply-templates>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  A direct application of a compiled child on this entry's parent, or
  a numeric operation that dataizes such an application as its operand.
  A capture is reused only when its full arithmetic and input paths
  agree with a computation already available in the caller.
  -->
  <xsl:function name="eo:helped" as="element()?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:param name="names" as="xs:string*"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="attribute" select="eo:spelled(substring-after($record/@of, '.'))"/>
    <xsl:variable name="binds" select="eo:binds($record)"/>
    <xsl:variable name="operation" select="eo:folding($meta)[@λ = ('L_number_plus', 'L_number_times', 'L_number_div')]"/>
    <xsl:variable name="closure" select="$eo:closures[@name = $attribute][deep-equal(sort(tokenize(@arguments, ' ')), sort($binds/@attr ! string(.)))][deep-equal(eo:application($meta)[@java = 'new PhApplication']/*[1], eo:taking($eo:self, $attribute))]"/>
    <xsl:choose>
      <xsl:when test="count($closure) = 1">
        <xsl:variable name="capture" select="$names[starts-with(., '𝜎')][eo:signature(., '') = $closure/@signature][1]"/>
        <xsl:variable name="args" as="element()*" select="for $arg in tokenize($closure/@arguments, ' ') return $binds[@attr = $arg] ! (if (self::meta) then eo:figure(normalize-space(.), 'The numeric helper ' || $meta, true()) else eo:cast(eo:bound(., 'The numeric helper ' || $meta), 'Phi', 'double'))"/>
        <xsl:if test="exists($capture) and empty($args/descendant-or-self::cast[@from = 'Phi'])">
          <helper class="{$closure/@class}" type="double">
            <supplier type="double">
              <xsl:sequence select="eo:cast(eo:call($capture), eo:type($capture), 'double')"/>
            </supplier>
            <xsl:sequence select="$args"/>
          </helper>
        </xsl:if>
      </xsl:when>
      <xsl:when test="exists($operation) and $binds[self::meta]">
        <xsl:variable name="right" select="eo:helped(normalize-space($binds), $names)"/>
        <xsl:variable name="payload" select="eo:number-payload(substring-before($record/@of, '.'))"/>
        <xsl:if test="exists($right) and exists($payload) and eo:type($payload) = 'double'">
          <xsl:sequence select="eo:operating($operation, (eo:call($payload), $right))"/>
        </xsl:if>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!-- A structural key for pure arithmetic over the same numeric inputs. -->
  <xsl:function name="eo:signature" as="xs:string?" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="lambda" select="key('eo:minted', $symbol, $eo:doc)[1] ! eo:lambda($symbol)"/>
    <xsl:choose>
      <xsl:when test="eo:constant($symbol)">
        <xsl:sequence select="upper-case(eo:bytes($symbol))[matches(., '^([0-9A-F]{2}-){7}[0-9A-F]{2}$')]"/>
      </xsl:when>
      <xsl:when test="map:contains($eo:voids, $symbol)">
        <xsl:variable name="binding" select="$eo:voids($symbol)"/>
        <xsl:sequence select="if ($binding[2] = 'number' and starts-with($binding[1], $prefix)) then 'input(' || substring($binding[1], string-length($prefix) + 1) || ')' else ()"/>
      </xsl:when>
      <xsl:when test="$lambda = ('L_bytes_as_bytes', 'L_dataized') and count(eo:operands($symbol)) = 1">
        <xsl:sequence select="eo:signature(eo:operands($symbol), $prefix)"/>
      </xsl:when>
      <xsl:when test="$lambda = ('L_number_plus', 'L_number_minus', 'L_number_times', 'L_number_div', 'L_number_abs', 'L_number_floor', 'L_number_neg') and eo:type($symbol) = 'double'">
        <xsl:variable name="operands" select="eo:operands($symbol)"/>
        <xsl:variable name="parts" select="$operands ! eo:signature(., $prefix)"/>
        <xsl:sequence select="if (count($parts) = count($operands) and sum($parts ! string-length(.)) lt 65536) then concat($lambda, '(', string-join($parts, ','), ')') else ()"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!--
  The atom of an attribute of "number" whose only input is the data of
  that number, and which gives a number, or nothing when it is no such
  atom. It has one static method over the double of that input, and two
  ways into it: the lambda, which dataizes the input first, and "literal",
  which the transpiler calls when the input is a constant, so neither the
  object of the input nor the object of the result is built. When the
  method throws, or gives no finite number, "literal" leaves the answer to
  the object itself. The lambda dataizes the input before anything else,
  so the method is used only when every path reads that input as a double.
  The input has a method that keeps its bytes, since the program runs the
  lambda again for every attribute it takes off the atom. After the atom go
  the methods it lends to the atoms of its children, as "eo:lent" finds.
  -->
  <xsl:function name="eo:literate" as="element()*">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:variable name="void" select="map:keys($eo:voids)"/>
    <xsl:variable name="data" select="$tree/tree/main[count(*) = 1]/return/call[@java = 'new Data.ToPhi']/*[@type = ('double', 'byte[]')]"/>
    <xsl:if test="matches($locator, '^Φ\.number\.[^.]+$') and count($void) = 1 and deep-equal($eo:voids?*, ('ρ', 'number')) and eo:numbered() and exists($data)">
      <xsl:variable name="whole" as="document-node()">
        <xsl:apply-templates select="$tree" mode="eo:unboxed">
          <xsl:with-param name="voids" select="$void" tunnel="yes"/>
          <xsl:with-param name="cuts" select="()" tunnel="yes"/>
          <xsl:with-param name="bare" select="true()" tunnel="yes"/>
        </xsl:apply-templates>
      </xsl:variable>
      <xsl:variable name="level" select="eo:named($whole)"/>
      <xsl:variable name="lent" select="eo:lent($level, $void)"/>
      <xsl:variable name="placed" select="eo:placed(eo:strictly(eo:borrowing($level, $lent[@core = 'true']/@name ! string(.), $void)), ())"/>
      <xsl:if test="$placed/tree/main//local[@void] and empty($placed/tree/slot) and empty($placed//(self | take | call | lazy)) and eo:sure-double($tree/tree/main, $void, false())">
        <java numeric="true">
          <xsl:value-of select="eo:java('        return new Data.ToPhi(number(' || eo:printed(eo:value($void, 'double')) || '));&#10;', eo:kernel('private static double number', 'final double ' || $void, $placed/tree/main/*) || string-join($lent) || $eo:literal || eo:method(key('eo:slots', $void, $tree), '    '))"/>
        </java>
        <xsl:sequence select="$lent[@signature]"/>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <!-- The way into the static method of an atom of "number" for a constant. -->
  <xsl:variable name="eo:literal" as="xs:string" select="'&#10;    static Phi literal(final double value, final java.util.function.Supplier&lt;Phi&gt; origin) {&#10;        final Phi ordinary = new PhLazy(origin);&#10;        return new PhApplication(() -&gt; ordinary, () -&gt; {&#10;            try {&#10;                final double result = number(value);&#10;                if (Double.isFinite(result)) {&#10;                    return java.nio.ByteBuffer.allocate(8).putDouble(result).array();&#10;                }&#10;            } catch (final ExFailure failure) {&#10;                return ordinary.delta();&#10;            }&#10;            return ordinary.delta();&#10;        });&#10;    }&#10;'"/>
  <!-- The tree where a helper takes its capture right away, since nothing about it can be seen from outside. -->
  <xsl:function name="eo:strictly" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:apply-templates select="$tree" mode="eo:strictly"/>
  </xsl:function>
  <xsl:mode name="eo:strictly" on-no-match="shallow-copy"/>
  <xsl:template match="supplier" mode="eo:strictly">
    <xsl:apply-templates select="*" mode="#current"/>
  </xsl:template>
  <!--
  Whether every path to the end of a block reads this void as a double,
  when the reader of the block takes its value as a double, or as it is.
  A slot that only hands the void on is read as a double when its own
  reader reads it so. A side that throws comes to no end, so the other
  side alone decides.
  -->
  <xsl:function name="eo:sure-double" as="xs:boolean" cache="yes">
    <xsl:param name="block" as="element()"/>
    <xsl:param name="void" as="xs:string"/>
    <xsl:param name="doubled" as="xs:boolean"/>
    <xsl:variable name="sides" select="$block/fork/(left | right)[not(throw)]"/>
    <xsl:sequence select="(some $read in eo:strict($block/(return | fork/test)/*) satisfies eo:reads-double($read, $void, $read/parent::cast/@to = 'double' or ($doubled and exists($read/parent::return)))) or (exists($sides) and (every $side in $sides satisfies eo:sure-double($side, $void, $doubled)))"/>
  </xsl:function>
  <!-- Whether a read, taken as a double or as it is, reads this void as a double. -->
  <xsl:function name="eo:reads-double" as="xs:boolean">
    <xsl:param name="read" as="element(read)"/>
    <xsl:param name="void" as="xs:string"/>
    <xsl:param name="doubled" as="xs:boolean"/>
    <xsl:sequence select="if ($read/@of = $void) then $doubled else exists(key('eo:slots', $read/@of, root($read))[eo:sure-double(., $void, $doubled)])"/>
  </xsl:function>
</xsl:stylesheet>
