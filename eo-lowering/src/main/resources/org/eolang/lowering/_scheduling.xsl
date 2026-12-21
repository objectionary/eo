<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_scheduling" version="3.0">
  <!--
  Here we schedule the reads of a numeric level: every value is read into
  a local at its first use, inside the branch that needs it, so that the
  level computes it once and never reads it where it is out of scope.
  A stylesheet that includes this one also includes "_numeric.xsl", whose
  variable "eo:numeric-return" finds the one return of a level.
  -->
  <!--
  Schedule the numeric level in one invocation, keeping branch scopes.
  Bound the resulting method size to stay below the Java bytecode limit.
  -->
  <xsl:function name="eo:scheduled" as="xs:string?">
    <xsl:param name="body" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="capture" as="xs:string?"/>
    <xsl:if test="map:size($pieces) le 128 and matches($body, $eo:numeric-return)">
      <xsl:variable name="state" select="eo:schedule-expression(replace($body, $eo:numeric-return, '$1'), $pieces, $voids, $capture, map{'known': (), 'blocked': (), 'busy': (), 'lines': ()})"/>
      <xsl:if test="exists($state)">
        <xsl:variable name="java" select="string-join($state?lines, '') || '        return ' || $state?expression || ';&#10;'"/>
        <xsl:sequence select="$java[string-length(.) le 32768]"/>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:literal-schedule" as="map(*)?">
    <xsl:param name="body" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:if test="map:size($pieces) le 256 and matches($body, $eo:numeric-return)">
      <xsl:sequence select="eo:literal-region(replace($body, $eo:numeric-return, '$1'), $pieces, ())"/>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:literal-region" as="map(*)?">
    <xsl:param name="expression" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:param name="retained" as="xs:string*"/>
    <xsl:variable name="state" select="eo:schedule-expression($expression, $pieces, (), (), map{'literal': true(), 'retained': $retained, 'known': (), 'blocked': (), 'busy': (), 'lines': ()})"/>
    <xsl:if test="exists($state)">
      <xsl:variable name="body" select="string-join($state?lines, '') || '        return ' || $state?expression || ';&#10;'"/>
      <xsl:variable name="calls" select="map:for-each($pieces, function($name, $java) {map{$name: eo:calls($java)}}) =&gt; map:merge()"/>
      <xsl:variable name="live" select="eo:called($calls, distinct-values(($retained, $state?shared, eo:calls($body))))"/>
      <xsl:choose>
        <xsl:when test="exists($live[not(. = $retained)])">
          <xsl:sequence select="eo:literal-region($expression, $pieces, $live)"/>
        </xsl:when>
        <xsl:when test="string-length($body) le 32768">
          <xsl:sequence select="map{'body': $body, 'retained': $live}"/>
        </xsl:when>
      </xsl:choose>
    </xsl:if>
  </xsl:function>
  <!--
  Only expressions with strict operands can move their reads to locals.
  A comparison reads both operands, and a recursive call occupies
  the entire expression. All other Java stays in the original frame.
  -->
  <xsl:function name="eo:schedule-expression" as="map(*)?">
    <xsl:param name="expression" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="capture" as="xs:string?"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="read" select="'this\.([𝜎𝑛𝑒][0-9_]+)(\(\))?'"/>
    <xsl:variable name="recursive" select="matches($expression, '^new Level\(.+\)\.lambda\(\)$')"/>
    <xsl:variable name="args" select="if ($recursive) then replace($expression, '^new Level\((.+)\)\.lambda\(\)$', '$1') else $expression"/>
    <xsl:variable name="plain" select="replace(replace(replace(if ($state?literal) then replace($args, 'this.input', '0', 'q') else $args, $read, '0'), 'Double\.longBitsToDouble\(0x[0-9A-F]+L\)|Math\.(abs|floor)', '0'), '[0-9]+(\.[0-9]+(e-?[0-9]+)?d)?', '0')"/>
    <xsl:variable name="strict" select="matches($plain, '^[0\s()+*/-]+$') or matches($plain, '^[0\s()+*/-]+ [&lt;&gt;] [0\s()+*/-]+$') or $args = ('true', 'false') or ($recursive and matches($plain, '^[0\s()+*/,-]+$')) or matches($plain, '^0\[0\] == -0$') or ($state?literal and (matches($args, '^new BytesOf\(' || $eo:named-call || '\)\.asNumber\(\)$') or matches($args, '^java\.nio\.ByteBuffer\.allocate\(8\)\.putDouble\(' || $eo:named-call || '\)\.array\(\)$')))"/>
    <xsl:if test="count($state?lines) lt 512 and $strict">
      <xsl:iterate select="analyze-string($args, $read)/*">
        <xsl:param name="region" select="$state"/>
        <xsl:param name="java" as="xs:string" select="''"/>
        <xsl:on-completion select="map:put($region, 'expression', if ($recursive) then 'number(' || (if (exists($capture)) then 'capture, ' else '') || $java || ')' else $java)"/>
        <xsl:variable name="name" select="string(*:group[@nr = 1])"/>
        <xsl:variable name="next" as="map(*)?">
          <xsl:choose>
            <xsl:when test="not(self::*:match)">
              <xsl:sequence select="map:put($region, 'expression', string(.))"/>
            </xsl:when>
            <xsl:when test="$name = $voids and string(.) = 'this.' || $name">
              <xsl:sequence select="map:put($region, 'expression', $name)"/>
            </xsl:when>
            <xsl:when test="$name = $capture and string(.) = 'this.' || $name || '()'">
              <xsl:variable name="local" select="'operand' || count($region?lines)"/>
              <xsl:sequence select="map:merge(($region, map{'lines': ($region?lines, '        final double ' || $local || ' = capture.getAsDouble();&#10;'), 'expression': $local}), map{'duplicates': 'use-last'})"/>
            </xsl:when>
            <xsl:when test="string(.) = 'this.' || $name || '()'">
              <xsl:sequence select="eo:schedule-slot($name, $pieces, $voids, $capture, $region)"/>
            </xsl:when>
          </xsl:choose>
        </xsl:variable>
        <xsl:choose>
          <xsl:when test="empty($next)">
            <xsl:break select="()"/>
          </xsl:when>
          <xsl:otherwise>
            <xsl:next-iteration>
              <xsl:with-param name="region" select="$next"/>
              <xsl:with-param name="java" select="$java || $next?expression"/>
            </xsl:next-iteration>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:iterate>
    </xsl:if>
    <xsl:if test="$state?literal and not($strict)">
      <xsl:sequence select="map:put($state, 'expression', $expression)"/>
    </xsl:if>
  </xsl:function>
  <!-- Read a cached slot at its first use, rejecting cycles and out-of-scope reads. -->
  <xsl:function name="eo:schedule-slot" as="map(*)?">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="capture" as="xs:string?"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:choose>
      <xsl:when test="$name = $state?known">
        <xsl:sequence select="map:put($state, 'expression', $name)"/>
      </xsl:when>
      <xsl:when test="map:contains($pieces, $name) and not($name = ($state?blocked, $state?busy, $state?retained))">
        <xsl:variable name="java" select="$pieces($name)"/>
        <xsl:variable name="type" select="(('double', 'boolean', 'byte[]')[contains($java, 'private ' || . || ' ' || $name || '()')], '')[1]"/>
        <xsl:variable name="prefix" select="'        if (this.' || $name || ' != null) {&#10;            return this.' || $name || ';&#10;        }&#10;'"/>
        <xsl:variable name="body" select="substring-after($java, $prefix)"/>
        <xsl:variable name="single" select="'^        return this\.' || $name || ' = ([^&#10;]+);&#10;    \}&#10;$'"/>
        <xsl:variable name="fork" select="'^        if \(([^&#10;]+)\) \{&#10;            return this\.' || $name || ' = ([^&#10;]+);&#10;        \} else \{&#10;            return this\.' || $name || ' = ([^&#10;]+);&#10;        \}&#10;    \}&#10;$'"/>
        <xsl:variable name="region" select="map:put($state, 'busy', ($state?busy, $name))"/>
        <xsl:variable name="result" as="map(*)?">
          <xsl:choose>
            <xsl:when test="$type != '' and matches($body, $single)">
              <xsl:sequence select="eo:schedule-expression(replace($body, $single, '$1'), $pieces, $voids, $capture, $region) ! map:put(., 'lines', (?lines, '        final ' || $type || ' ' || $name || ' = ' || ?expression || ';&#10;'))"/>
            </xsl:when>
            <xsl:when test="($type = ('double', 'boolean') or ($state?literal and $type = 'byte[]')) and matches($body, $fork)">
              <xsl:sequence select="eo:schedule-fork($name, $type, replace($body, $fork, '$1'), replace($body, $fork, '$2'), replace($body, $fork, '$3'), $pieces, $voids, $capture, $region)"/>
            </xsl:when>
          </xsl:choose>
        </xsl:variable>
        <xsl:sequence select="if (exists($result) and (not($state?literal) or string-length(string-join($result?lines, '')) le 32768)) then map:merge(($result, map{'known': ($result?known, $name), 'busy': $state?busy, 'expression': $name}), map{'duplicates': 'use-last'}) else if ($state?literal) then eo:literal-read($name, $pieces, $state) else ()"/>
      </xsl:when>
      <xsl:when test="$state?literal and map:contains($pieces, $name) and not($name = $state?busy)">
        <xsl:sequence select="eo:literal-read($name, $pieces, $state)"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <xsl:function name="eo:literal-read" as="map(*)?">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="type" select="(('double', 'boolean', 'byte[]')[contains($pieces($name), 'private ' || . || ' ' || $name || '()')], '')[1]"/>
    <xsl:if test="$type != ''">
      <xsl:variable name="local" select="'operand' || count($state?lines)"/>
      <xsl:sequence select="map:merge(($state, map{'lines': ($state?lines, '        final ' || $type || ' ' || $local || ' = this.' || $name || '();&#10;'), 'expression': $local}), map{'duplicates': 'use-last'})"/>
    </xsl:if>
  </xsl:function>
  <!--
  Values first read inside either arm cannot be read after the merge.
  Keep the cache representation if later reads would need those values.
  -->
  <xsl:function name="eo:schedule-fork" as="map(*)?">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="type" as="xs:string"/>
    <xsl:param name="condition" as="xs:string"/>
    <xsl:param name="left" as="xs:string"/>
    <xsl:param name="right" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="capture" as="xs:string?"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="test" select="eo:schedule-expression($condition, $pieces, $voids, $capture, $state)"/>
    <xsl:variable name="yes" select="$test ! eo:schedule-expression($left, $pieces, $voids, $capture, .)"/>
    <xsl:variable name="no" select="if (exists($yes)) then eo:schedule-expression($right, $pieces, $voids, $capture, if ($state?literal) then $test else map:put($test, 'lines', $yes?lines)) else ()"/>
    <xsl:if test="exists($no)">
      <xsl:variable name="start" select="count($test?lines)"/>
      <xsl:variable name="middle" select="count($yes?lines)"/>
      <xsl:choose>
        <xsl:when test="$state?literal">
          <xsl:sequence select="eo:literal-fork($name, $type, $test, $yes, $no)"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:sequence select="map:merge(($test, map{'blocked': distinct-values(($yes?blocked, $no?blocked, ($yes?known, $no?known)[not(. = $test?known)])), 'lines': ($test?lines, '        final ' || $type || ' ' || $name || ';&#10;', '        if (' || $test?expression || ') {&#10;', subsequence($yes?lines, $start + 1) ! ('    ' || .), '            ' || $name || ' = ' || $yes?expression || ';&#10;', '        } else {&#10;', subsequence($no?lines, $middle + 1) ! ('    ' || .), '            ' || $name || ' = ' || $no?expression || ';&#10;', '        }&#10;')}), map{'duplicates': 'use-last'})"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:literal-fork" as="map(*)">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="type" as="xs:string"/>
    <xsl:param name="test" as="map(*)"/>
    <xsl:param name="yes" as="map(*)"/>
    <xsl:param name="no" as="map(*)"/>
    <xsl:variable name="left" select="subsequence($yes?lines, count($test?lines) + 1)"/>
    <xsl:variable name="right" select="subsequence($no?lines, count($test?lines) + 1)"/>
    <xsl:variable name="length" select="min((count($left) + 1, count($right) + 1, for $index in 1 to min((count($left), count($right))) return $index[$left[$index] != $right[$index]])) - 1"/>
    <xsl:variable name="common" select="subsequence($left, 1, $length)"/>
    <xsl:variable name="known" select="($test?known, ($yes?known[. = $no?known])[some $line in $common satisfies some $type in ('double', 'boolean', 'byte[]') satisfies (starts-with($line, '        final ' || $type || ' ' || . || ' ') or starts-with($line, '        final ' || $type || ' ' || . || ';'))])"/>
    <xsl:variable name="condition" select="$name || 'Condition'"/>
    <xsl:variable name="java" select="'        final ' || $type || ' ' || $name || ';&#10;        if (' || $condition || ') {&#10;' || string-join(subsequence($left, $length + 1) ! replace(., '^ +', '    $0', 'm'), '') || '            ' || $name || ' = ' || $yes?expression || ';&#10;        } else {&#10;' || string-join(subsequence($right, $length + 1) ! replace(., '^ +', '    $0', 'm'), '') || '            ' || $name || ' = ' || $no?expression || ';&#10;        }&#10;'"/>
    <xsl:sequence select="map:merge(($test, map{'known': distinct-values($known), 'shared': distinct-values(($yes?shared, $no?shared, $yes?known[. = $no?known][not(. = $known)])), 'blocked': distinct-values(($yes?blocked, $no?blocked, ($yes?known, $no?known)[not(. = $known)])), 'lines': ($test?lines, '        final boolean ' || $condition || ' = ' || $test?expression || ';&#10;', $common, $java)}), map{'duplicates': 'use-last'})"/>
  </xsl:function>
</xsl:stylesheet>
