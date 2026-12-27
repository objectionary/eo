<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_printing" version="3.0">
  <!--
  Here we print Java from the tree. Nobody reads that Java back: whatever
  has to be known about a value is known from its node, before it comes
  here.
  -->
  <!--
  How tight the Java of a value holds together, from 1 for the loosest to
  16 for a single term, in the order of precedence of Java. A value inside
  a tighter one goes into parentheses.
  -->
  <xsl:function name="eo:rank" as="xs:integer">
    <xsl:param name="value" as="element()"/>
    <xsl:choose>
      <xsl:when test="$value/self::op">
        <xsl:sequence select="xs:integer((eo:spelling-row($value)/@rank, 16)[1])"/>
      </xsl:when>
      <xsl:when test="$value/self::pick or $value/self::guard">
        <xsl:sequence select="3"/>
      </xsl:when>
      <xsl:when test="$value/self::bits or $value/self::not[bits] or $value/self::cast[@from = 'byte[]' and @to = 'boolean']">
        <xsl:sequence select="9"/>
      </xsl:when>
      <xsl:when test="$value/self::minus">
        <xsl:sequence select="12"/>
      </xsl:when>
      <xsl:when test="$value/self::less">
        <xsl:sequence select="10"/>
      </xsl:when>
      <xsl:when test="$value/self::not or $value/self::negative or $value/self::const[starts-with(., '-')]">
        <xsl:sequence select="14"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="16"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- The line of the table of operations that spells an operation in Java. -->
  <xsl:function name="eo:spelling-row" as="element(op)">
    <xsl:param name="value" as="element()"/>
    <xsl:sequence select="$eo:operations[@λ = $value/@λ][empty(*)][1]"/>
  </xsl:function>
  <!-- The Java of a value, in parentheses when it is looser than its place wants. -->
  <xsl:function name="eo:printed" as="xs:string">
    <xsl:param name="value" as="element()"/>
    <xsl:param name="rank" as="xs:integer"/>
    <xsl:sequence select="if (eo:rank($value) lt $rank) then '(' || eo:printed($value) || ')' else eo:printed($value)"/>
  </xsl:function>
  <xsl:function name="eo:printed" as="xs:string">
    <xsl:param name="value" as="element()"/>
    <xsl:variable name="java" as="item()*">
      <xsl:apply-templates select="$value" mode="eo:java"/>
    </xsl:variable>
    <xsl:sequence select="string-join($java, '')"/>
  </xsl:function>
  <xsl:mode name="eo:java" on-no-match="fail"/>
  <xsl:template match="raw | const" mode="eo:java">
    <xsl:sequence select="string(.)"/>
  </xsl:template>
  <xsl:template match="local" mode="eo:java">
    <xsl:sequence select="string(@name)"/>
  </xsl:template>
  <xsl:template match="self" mode="eo:java">
    <xsl:sequence select="'this.take(&quot;ρ&quot;)'"/>
  </xsl:template>
  <xsl:template match="copy" mode="eo:java">
    <xsl:sequence select="'this.copy'"/>
  </xsl:template>
  <xsl:template match="field" mode="eo:java">
    <xsl:sequence select="'this.' || @name"/>
  </xsl:template>
  <xsl:template match="read" mode="eo:java">
    <xsl:sequence select="(if (@outer) then eo:class() || '.' else '') || 'this.' || @of || '(' || translate(@params, ' ', ',') ! replace(., ',', ', ') || ')'"/>
  </xsl:template>
  <xsl:template match="take" mode="eo:java">
    <xsl:sequence select="eo:printed(*, 16) || '.take(&quot;' || eo:literal(@name) || '&quot;)'"/>
  </xsl:template>
  <xsl:template match="call" mode="eo:java">
    <xsl:sequence select="@java || eo:listed(*)"/>
  </xsl:template>
  <xsl:template match="next" mode="eo:java">
    <xsl:sequence select="'new Level' || eo:listed(*) || '.lambda()'"/>
  </xsl:template>
  <xsl:template match="next[@static]" mode="eo:java">
    <xsl:sequence select="'number' || eo:listed(*)"/>
  </xsl:template>
  <xsl:template match="helper" mode="eo:java">
    <xsl:sequence select="@class || '.number' || eo:listed(*)"/>
  </xsl:template>
  <xsl:template match="borrow" mode="eo:java">
    <xsl:sequence select="@method || eo:listed(*)"/>
  </xsl:template>
  <xsl:template match="pull" mode="eo:java">
    <xsl:sequence select="'capture.getAsDouble()'"/>
  </xsl:template>
  <xsl:template match="supplier" mode="eo:java">
    <xsl:sequence select="'() -&gt; ' || eo:printed(*)"/>
  </xsl:template>
  <xsl:template match="lazy" mode="eo:java">
    <xsl:sequence select="'new PhLazy(() -&gt; ' || eo:printed(*) || ')'"/>
  </xsl:template>
  <xsl:template match="not" mode="eo:java">
    <xsl:sequence select="'!' || eo:printed(*, 14)"/>
  </xsl:template>
  <xsl:template match="not[bits]" mode="eo:java">
    <xsl:sequence select="eo:compared(bits, ' != ')"/>
  </xsl:template>
  <xsl:template match="minus" mode="eo:java">
    <xsl:sequence select="eo:printed(*[1], 12) || ' - ' || eo:printed(*[2], 13)"/>
  </xsl:template>
  <xsl:template match="negative" mode="eo:java">
    <xsl:sequence select="'-' || eo:printed(*, 15)"/>
  </xsl:template>
  <xsl:template match="less" mode="eo:java">
    <xsl:sequence select="eo:printed(*[1], 11) || ' &lt; ' || eo:printed(*[2], 11)"/>
  </xsl:template>
  <xsl:template match="pick" mode="eo:java">
    <xsl:sequence select="eo:printed(*[1], 4) || ' ? ' || eo:printed(*[2], 3) || ' : ' || eo:printed(*[3], 3)"/>
  </xsl:template>
  <xsl:template match="bits" mode="eo:java">
    <xsl:sequence select="eo:compared(., ' == ')"/>
  </xsl:template>
  <xsl:template match="cast[@from = 'Phi']" mode="eo:java">
    <xsl:sequence select="'new Dataized(' || eo:printed(*) || ').' || map {'byte[]': 'take', 'double': 'asNumber', 'boolean': 'asBool', 'String': 'asString'}(@to) || '()'"/>
  </xsl:template>
  <xsl:template match="cast[@from = 'byte[]'][@to = 'double']" mode="eo:java">
    <xsl:sequence select="'new BytesOf(' || eo:printed(*) || ').asNumber()'"/>
  </xsl:template>
  <xsl:template match="cast[@from = 'byte[]'][@to = 'boolean']" mode="eo:java">
    <xsl:sequence select="eo:printed(*, 16) || '[0] == -1'"/>
  </xsl:template>
  <xsl:template match="cast[@from = 'double'][@to = 'byte[]']" mode="eo:java">
    <xsl:sequence select="'java.nio.ByteBuffer.allocate(8).putDouble(' || eo:printed(*) || ').array()'"/>
  </xsl:template>
  <xsl:template match="cast[@from = 'boolean'][@to = 'byte[]']" mode="eo:java">
    <xsl:sequence select="'new byte[] {(byte) (' || eo:printed(*, 4) || ' ? 0xFF : 0x00)}'"/>
  </xsl:template>
  <!-- The Java that compares the raw bits of two doubles by an operator. -->
  <xsl:function name="eo:compared" as="xs:string">
    <xsl:param name="bits" as="element(bits)"/>
    <xsl:param name="operator" as="xs:string"/>
    <xsl:sequence select="string-join($bits/* ! (if (self::const) then '0x' || translate(@bytes, '-', '') || 'L' else 'Double.doubleToRawLongBits(' || eo:printed(.) || ')'), $operator)"/>
  </xsl:function>
  <!--
  An operation is its line of the table with every hole filled. The right
  operand of an arithmetic operator goes into parentheses when it is an
  operator as loose as this one, since Java would otherwise start from the
  left, and doubles do not add up the same in another order.
  -->
  <xsl:template match="op" mode="eo:java">
    <xsl:variable name="row" select="eo:spelling-row(.)"/>
    <xsl:variable name="rank" select="xs:integer(($row/@rank, 0)[1])"/>
    <xsl:sequence select="eo:filling(string($row), *, if ($rank = 14) then 0 else $rank)"/>
  </xsl:template>
  <!--
  The equality of two values that are both a "Double" and not a "double". Java
  would compare them as objects, so the first one is turned into a "double".
  -->
  <xsl:template match="op[@λ = 'L_number_eq'][every $side in * satisfies eo:boxed($side)]" mode="eo:java">
    <xsl:sequence select="'(double) ' || eo:printed(*[1], 14) || ' == ' || eo:printed(*[2], 9)"/>
  </xsl:template>
  <!-- Whether the Java of a value gives a "Double", as "asNumber" does, or picks one of two such values. -->
  <xsl:function name="eo:boxed" as="xs:boolean">
    <xsl:param name="value" as="element()"/>
    <xsl:sequence select="exists($value/self::cast[@to = 'double']) or exists($value/self::pick[eo:boxed(*[2])][eo:boxed(*[3])])"/>
  </xsl:function>
  <!--
  An operation with a check of its bounds in front of it: while the
  operands stay in the bounds, it gives what the operation computes, and
  out of them its last operand.
  -->
  <xsl:template match="guard" mode="eo:java">
    <xsl:variable name="row" select="eo:spelling-row(.)"/>
    <xsl:sequence select="eo:filling(eo:guard-of($row, count(*)), *, 0)"/>
  </xsl:template>
  <!-- The Java of an operation with the check of its bounds, with a hole for every operand and the fallback. -->
  <xsl:function name="eo:guard-of" as="xs:string">
    <xsl:param name="op" as="element()"/>
    <xsl:param name="last" as="xs:integer"/>
    <xsl:sequence select="'(long) ⟨2⟩ + (long) ⟨3⟩ &lt;= ' || $op/@size || ' ? ' || $op || ' : ⟨' || $last || '⟩'"/>
  </xsl:function>
  <!-- The holes of a line of the table of operations, by the number of their operand, as they stand in its Java. -->
  <xsl:function name="eo:holes" as="xs:integer*">
    <xsl:param name="op" as="element()"/>
    <xsl:param name="guarded" as="xs:boolean"/>
    <xsl:variable name="java" select="if ($guarded) then eo:guard-of($op, count(tokenize($op/@args, ' ')) + 1) else string($op)"/>
    <xsl:sequence select="if ($op/*) then $op//hole/@at ! xs:integer(.) else analyze-string($java, '⟨([0-9]+)⟩')//*:group ! xs:integer(.)"/>
  </xsl:function>
  <!--
  A line of the table of operations, where every hole is filled with the
  Java of its operand. An operand something is taken off is a single term.
  -->
  <xsl:function name="eo:filling" as="xs:string">
    <xsl:param name="template" as="xs:string"/>
    <xsl:param name="operands" as="element()*"/>
    <xsl:param name="rank" as="xs:integer"/>
    <xsl:variable name="java" as="xs:string*">
      <xsl:for-each select="analyze-string($template, '⟨([0-9]+)⟩')/*">
        <xsl:variable name="index" select="xs:integer((*:group, 0)[1])"/>
        <xsl:sequence select="if ($index = 0) then string(.) else eo:printed($operands[$index], if (starts-with(following-sibling::*[1], '.')) then 16 else if (matches(preceding-sibling::*[1], '\((long|double)\) $')) then 14 else $rank + (if ($rank gt 9 and $index gt 1) then 1 else 0))"/>
      </xsl:for-each>
    </xsl:variable>
    <xsl:sequence select="string-join($java, '')"/>
  </xsl:function>
  <!-- The Java of arguments, in parentheses, with commas between them. -->
  <xsl:function name="eo:listed" as="xs:string">
    <xsl:param name="args" as="element()*"/>
    <xsl:sequence select="'(' || string-join($args ! eo:printed(.), ', ') || ')'"/>
  </xsl:function>
  <!--
  The Java of statements, one per line, each as deep as its block. A
  "return" of a slot that keeps its value, whose name is given, keeps the
  value in the field of that name first, and a double or a bool in a field
  of its own type, with one more field that says it is there.
  -->
  <xsl:mode name="eo:statement" on-no-match="fail"/>
  <xsl:template match="let" mode="eo:statement">
    <xsl:param name="indent" as="xs:string" tunnel="yes"/>
    <xsl:sequence select="$indent || 'final ' || @type || ' ' || @name || ' = ' || eo:printed(*) || ';&#10;'"/>
  </xsl:template>
  <xsl:template match="declare" mode="eo:statement">
    <xsl:param name="indent" as="xs:string" tunnel="yes"/>
    <xsl:sequence select="$indent || 'final ' || @type || ' ' || @name || ';&#10;'"/>
  </xsl:template>
  <xsl:template match="assign" mode="eo:statement">
    <xsl:param name="indent" as="xs:string" tunnel="yes"/>
    <xsl:sequence select="$indent || @name || ' = ' || eo:printed(*) || ';&#10;'"/>
  </xsl:template>
  <xsl:template match="throw" mode="eo:statement">
    <xsl:param name="indent" as="xs:string" tunnel="yes"/>
    <xsl:sequence select="$indent || 'throw new ExFailure' || eo:listed(*) || ';&#10;'"/>
  </xsl:template>
  <xsl:template match="return" mode="eo:statement">
    <xsl:param name="indent" as="xs:string" tunnel="yes"/>
    <xsl:param name="field" as="xs:string" select="''" tunnel="yes"/>
    <xsl:param name="primitive" as="xs:boolean" select="false()" tunnel="yes"/>
    <xsl:choose>
      <xsl:when test="$field = ''">
        <xsl:sequence select="$indent || 'return ' || eo:printed(*) || ';&#10;'"/>
      </xsl:when>
      <xsl:when test="$primitive">
        <xsl:sequence select="string-join(('this.' || $field || ' = ' || eo:printed(*), 'this.' || $field || 'Ready = true', 'return this.' || $field) ! ($indent || . || ';&#10;'), '')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="$indent || 'return this.' || $field || ' = ' || eo:printed(*) || ';&#10;'"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <xsl:template match="if" mode="eo:statement">
    <xsl:param name="indent" as="xs:string" tunnel="yes"/>
    <xsl:sequence select="$indent || 'if (' || eo:printed(test/*) || ') {&#10;'"/>
    <xsl:apply-templates select="then/*" mode="#current">
      <xsl:with-param name="indent" select="$indent || '    '" tunnel="yes"/>
    </xsl:apply-templates>
    <xsl:choose>
      <xsl:when test="else[count(*) = 1]/if">
        <xsl:variable name="chain" as="item()*">
          <xsl:apply-templates select="else/if" mode="#current"/>
        </xsl:variable>
        <xsl:sequence select="$indent || '} else ' || substring-after(string-join($chain, ''), $indent)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:if test="else">
          <xsl:sequence select="$indent || '} else {&#10;'"/>
          <xsl:apply-templates select="else/*" mode="#current">
            <xsl:with-param name="indent" select="$indent || '    '" tunnel="yes"/>
          </xsl:apply-templates>
        </xsl:if>
        <xsl:sequence select="$indent || '}&#10;'"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <!-- The Java of the statements of a block, at the depth given. -->
  <xsl:function name="eo:stated" as="xs:string">
    <xsl:param name="statements" as="element()*"/>
    <xsl:param name="indent" as="xs:string"/>
    <xsl:variable name="java" as="item()*">
      <xsl:apply-templates select="$statements" mode="eo:statement">
        <xsl:with-param name="indent" select="$indent" tunnel="yes"/>
      </xsl:apply-templates>
    </xsl:variable>
    <xsl:sequence select="string-join($java, '')"/>
  </xsl:function>
  <!--
  The private method of a slot, starting with an empty line, which runs
  only when a reader calls it, so that what one side of an if alone reads
  is computed on that side alone. The method keeps what it computed in a
  field of the same name, so that every later reader gets it without
  computing it again, the way "AtOnce" keeps an attribute of an object of
  the program. A method that takes a record keeps nothing, since every
  record it is given makes its own, and so does a method that is told to
  keep nothing, since it is called only once.
  -->
  <xsl:function name="eo:method" as="xs:string">
    <xsl:param name="slot" as="element(slot)"/>
    <xsl:param name="indent" as="xs:string"/>
    <xsl:sequence select="eo:method($slot, $indent, true())"/>
  </xsl:function>
  <xsl:function name="eo:method" as="xs:string">
    <xsl:param name="slot" as="element(slot)"/>
    <xsl:param name="indent" as="xs:string"/>
    <xsl:param name="keeping" as="xs:boolean"/>
    <xsl:variable name="name" select="string($slot/@name)"/>
    <xsl:variable name="primitive" select="$slot/@type = ('double', 'boolean')"/>
    <xsl:variable name="kept" select="$keeping and $slot/@params = ''"/>
    <xsl:variable name="body" as="item()*">
      <xsl:apply-templates select="$slot/*" mode="eo:statement">
        <xsl:with-param name="indent" select="$indent || '    '" tunnel="yes"/>
        <xsl:with-param name="field" select="if ($kept) then $name else ''" tunnel="yes"/>
        <xsl:with-param name="primitive" select="$primitive" tunnel="yes"/>
      </xsl:apply-templates>
    </xsl:variable>
    <xsl:variable name="lines" as="xs:string*">
      <xsl:if test="$kept">
        <xsl:sequence select="'private ' || $slot/@type || ' ' || $name || ';'"/>
        <xsl:sequence select="('private boolean ' || $name || 'Ready;')[$primitive]"/>
        <xsl:sequence select="''"/>
      </xsl:if>
      <xsl:sequence select="'private ' || $slot/@type || ' ' || $name || '(' || string-join(tokenize($slot/@params, ' ')[. != ''] ! ('final Phi ' || .), ', ') || ') {'"/>
      <xsl:if test="$kept">
        <xsl:sequence select="'    if (this.' || $name || (if ($primitive) then 'Ready' else ' != null') || ') {', '        return this.' || $name || ';', '    }'"/>
      </xsl:if>
    </xsl:variable>
    <xsl:sequence select="string-join(('&#10;', $lines ! ((if (. = '') then '' else $indent || .) || '&#10;'), $body, $indent || '}&#10;'), '')"/>
  </xsl:function>
  <!--
  The whole Java file of the atom, around the body of its lambda and its
  other members, each of which starts with an empty line.
  -->
  <xsl:function name="eo:java" as="xs:string">
    <xsl:param name="body" as="xs:string"/>
    <xsl:param name="members" as="xs:string"/>
    <xsl:variable name="class" select="eo:class()"/>
    <xsl:variable name="wide" as="xs:string" select="string-join(('/*', ' * This file was generated by eo-lowering, from the protocol of the entry', ' * ' || $number || ', which is {@code ' || $locator || '}.', ' * What a few readers share is computed once: arithmetic in a local', ' * variable, and anything that asks an EO object for its data in a', ' * private method, which runs only when the first of them calls it.', ' */', 'package ' || eo:package() || ';', '', 'import org.eolang.*;', '', '/**', ' * The atom that took the place of the body of {@code ' || $locator || '}.', ' */', '@XmirObject(oname = &quot;' || eo:literal(string-join(eo:names(), '.')) || '&quot;)', 'public final class ' || $class || ' extends PhDefault implements Atom, Lowered {', '    public ' || $class || '() {', '        super(new Attrs(new Attr(Phi.RHO, new AtRho())));', '    }', '', '    @Override', '    public Phi lambda() {', $body || '    }', $members || '}', ''), '&#10;')"/>
    <xsl:sequence select="if ($terse) then eo:terse($wide) else $wide"/>
  </xsl:function>
  <!--
  The same Java with the two comments taken out, every empty line dropped,
  and the leading spaces of every line cut in half, which keeps every indent
  whole, since every indent of the generated Java is a multiple of four.
  -->
  <xsl:function name="eo:terse" as="xs:string">
    <xsl:param name="wide" as="xs:string"/>
    <xsl:sequence select="concat(string-join(tokenize($wide, '&#10;')[not(matches(., '^\s*/\*'))][not(matches(., '^\s*\*'))][normalize-space(.) != ''] ! eo:narrow(.), '&#10;'), '&#10;')"/>
  </xsl:function>
  <!-- The line with its leading spaces cut in half. -->
  <xsl:function name="eo:narrow" as="xs:string">
    <xsl:param name="line" as="xs:string"/>
    <xsl:variable name="lead" as="xs:integer">
      <xsl:choose>
        <xsl:when test="starts-with($line, ' ')">
          <xsl:sequence select="string-length(replace($line, '^( +)[^ ].*$', '$1'))"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:sequence select="0"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:variable>
    <xsl:sequence select="concat(substring('                                ', 1, $lead idiv 2), substring($line, $lead + 1))"/>
  </xsl:function>
</xsl:stylesheet>
