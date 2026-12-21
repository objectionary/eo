<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="_doubles" version="3.0">
  <!--
  Here we tell when a record of an atom of "number" is a double the atom
  can compute itself, with no copy of the atom built at all, and write the
  Java of that double.
  -->
  <!--
  The Java of the double a record of an atom of "number" computes, as the
  operation of its λ over two doubles, with no copy of the atom built, or
  nothing when the record is no such copy, as "eo:folding" tells. The atom
  reads the object the record takes the atom off as its "ρ", and the one
  the record binds as its "b", each as a double, as "eo:figure" reads it.
  A reader that reads the record as a number calls its method, and any
  other reader gets a number of that double, built only when the reader
  first asks it for anything, as "eo:computed" writes it, since EO
  computes the copy only then. The number has no "ρ" and no "b" of the
  copy, so the atom folds the copy only where the trace proves it takes
  the copy as a number, as "eo:proven-double" tells, and keeps the
  application the copy binds wherever it proves nothing.
  -->
  <xsl:function name="eo:folded" as="xs:string?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:param name="inline" as="xs:boolean"/>
    <xsl:variable name="op" select="eo:folding($meta)"/>
    <xsl:if test="exists($op)">
      <xsl:variable name="record" select="eo:record($meta)"/>
      <xsl:variable name="prefix" select="concat('The object ', $meta, ' of the entry ', $number)"/>
      <xsl:variable name="operands" select="(eo:figure(substring-before($record/@of, '.'), $prefix, $inline), eo:binds($record) ! (if (self::meta) then eo:figure(normalize-space(.), $prefix, $inline) else concat('new Dataized(', eo:bound(., $prefix), ').asNumber()')))"/>
      <xsl:sequence select="replace(replace(string($op), '⟨1⟩', $operands[1], 'q'), '⟨2⟩', $operands[2], 'q')"/>
    </xsl:if>
  </xsl:function>
  <!--
  Whether the trace proves the atom takes the copy as a number: phino put
  the body of the copy, or of a copy that only shares it, in a box, and
  dataized or evaluated it there; where it proves nothing, the application
  stays, as "eo:folded" explains.
  -->
  <xsl:function name="eo:proven-double" as="xs:boolean" cache="yes">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="names" as="xs:string*" select="distinct-values(($meta, $eo:run/shared[normalize-space(.) = $meta]/@meta ! string(.)))"/>
    <xsl:variable name="boxed" select="$eo:run/boxed[normalize-space(.) = $names ! concat(., '.φ')]"/>
    <xsl:sequence select="exists($boxed[ancestor::dataize]) or exists($eo:run/evaluate[@at = $boxed/@meta])"/>
  </xsl:function>
  <!--
  The operation the atom computes a record with, as "eo:folded" explains,
  or nothing: the meta names a record, not a path or a fork, the record
  takes an attribute off a meta that "eo:numeric" tells is a number, and
  binds its "b" and nothing else, while the λ of that attribute of
  "number", named the way the planting names the λ of a stub, has an
  operation over two doubles that computes a double. Every such atom
  computes it off its "ρ" and its "b".
  -->
  <xsl:function name="eo:folding" as="element()?" cache="yes">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="binds" select="eo:binds($record)"/>
    <xsl:variable name="of" select="string($record/@of)"/>
    <xsl:variable name="op" select="$eo:operations[@λ = concat('L_number_', replace(substring-after($of, '.'), '-', '_'))][@type = 'double'][@args = 'double double']"/>
    <xsl:sequence select="$op[eo:path($meta) = ''][empty(eo:sides($meta))][matches($of, '^[^.Φ]+\.[^.]+$')][count($binds) = 1][$binds[@attr = 'v🌵b'][self::meta or self::ref or self::symbol]][eo:numeric(substring-before($of, '.'))]"/>
  </xsl:function>
  <!--
  Whether the object a meta names is a number for sure: a copy of
  "number" that binds its "φ" and nothing else, a copy of such a number
  that binds nothing but its "ρ", a number the atom computes, as
  "eo:folded" explains, or a copy of an attribute of such a number that
  "eo:decorates" vouches for. EO has no types, so anything else may be
  any object, and an attribute taken off it may be the attribute of any
  other object.
  -->
  <xsl:function name="eo:numeric" as="xs:boolean" cache="yes">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="binds" select="eo:binds($record)"/>
    <xsl:sequence select="exists($record) and eo:path($meta) = '' and empty(eo:sides($meta)) and not(eo:entry(string($record/@meta))) and ($record/@of = 'Φ.number' and count($binds) = 1 and $binds/@attr = 'φ' or empty($binds) and matches(string($record/@of), '^[^.Φ]+$') and eo:numeric(string($record/@of)) or exists(eo:folding($meta)) or matches(string($record/@of), '^[^.Φ]+\.[^.]+$') and eo:numeric(substring-before($record/@of, '.')) and eo:decorates($record))"/>
  </xsl:function>
  <!--
  Whether a record that takes an attribute off a number and binds it
  stays a number, as the tables of "eo:infer" say: the attribute of
  "number" it copies is an atom that returns a number, or a formation
  whose body the tables say is a number and nothing else, with no copy
  whose body they cannot tell, the record binds nothing but its voids,
  and it has no attribute of its own that "number" has too, other than
  "ρ" and "φ". An attribute of "number" taken off the copy is then the
  one of the number its body comes to.
  -->
  <xsl:function name="eo:decorates" as="xs:boolean">
    <xsl:param name="record" as="element()"/>
    <xsl:variable name="type" select="key('eo:type', concat('Φ.number.', substring-after($record/@of, '.')), $eo:facts)[1]"/>
    <xsl:variable name="is" select="if ($type/@returns) then eo:head(string($type/@returns)) else eo:returns(string($type/@id))"/>
    <xsl:sequence select="exists($type) and count($is) = 1 and $is = 'Φ.number' and (exists($type/@returns) or empty(key('eo:row', concat($type/@id, '.φ'), $eo:answers)/(* | set/*)/self::unknown)) and (every $bind in eo:binds($record) satisfies exists($type/attr[@name = $bind/@attr][@void = 'true'])) and empty($type/attr[not(@name = ('ρ', 'φ'))][@name = key('eo:type', 'Φ.number', $eo:facts)[1]/attr/@name])"/>
  </xsl:function>
  <!--
  The Java of the double a meta comes to, as the atom of a number reads
  its operand: the literal of the bytes of a constant number, as
  "eo:datum" finds them, the method of a record the atom
  computes as a double, as "eo:folded" explains, the double of the object
  a copy that binds nothing but its "ρ" copies, since such a copy is that
  object, as "eo:binds" explains, or else the object of the meta,
  dataized and read as a double.
  -->
  <xsl:function name="eo:figure" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:param name="inline" as="xs:boolean"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="datum" select="eo:datum($meta)"/>
    <xsl:choose>
      <xsl:when test="exists($datum)">
        <xsl:sequence select="eo:literal-of($datum, 'double')"/>
      </xsl:when>
      <xsl:when test="$inline and exists(eo:folding($meta)) and not(eo:proven-double(string($record/@meta)))">
        <xsl:sequence select="concat('(', eo:folded($meta, true()), ')')"/>
      </xsl:when>
      <xsl:when test="exists(eo:folding($meta))">
        <xsl:sequence select="concat('this.', eo:slot(string($record/@meta)), '()')"/>
      </xsl:when>
      <xsl:when test="exists($record) and eo:path($meta) = '' and empty(eo:sides($meta)) and not(eo:entry(string($record/@meta))) and empty(eo:binds($record)) and matches(string($record/@of), '^[^.Φ]+$')">
        <xsl:sequence select="eo:figure(string($record/@of), $prefix, $inline)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="concat('new Dataized(', eo:computed($meta, $prefix), ').asNumber()')"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The eight bytes of a constant number a meta names, as phino writes
  bytes, or nothing: the record of the meta copies "number" and binds
  its "φ" alone, to a record that copies "bytes" and binds its "φ"
  alone, to a constant of eight bytes.
  -->
  <xsl:function name="eo:datum" as="xs:string?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="inner" select="eo:binds($record[@of = 'Φ.number'])[self::meta][@attr = 'φ'][count(eo:binds($record)) = 1] ! eo:record(normalize-space(.))"/>
    <xsl:sequence select="normalize-space($inner[@of = 'Φ.bytes'][count(eo:binds(.)) = 1]/datum[@attr = 'φ'])[matches(., '^([0-9A-Fa-f]{2}-){7}[0-9A-Fa-f]{2}$')]"/>
  </xsl:function>
  <!-- The symbol inside a plain number constructed from a plain bytes object. -->
  <xsl:function name="eo:number-payload" as="xs:string?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)[@of = 'Φ.number'][count(eo:binds(.)) = 1]"/>
    <xsl:variable name="bytes" select="$record/meta[@attr = 'φ'] ! eo:record(normalize-space(.))"/>
    <xsl:sequence select="$bytes[@of = 'Φ.bytes'][count(eo:binds(.)) = 1]/symbol[@attr = 'φ'] ! normalize-space(.)"/>
  </xsl:function>
</xsl:stylesheet>
