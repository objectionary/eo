<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="_plans" version="3.0">
  <!--
  Here we plan what is planted in every void of a formation before its
  body runs: a symbol in the carrier the void holds, a tuple as its three
  voids, a formation of the build with its own voids planted in turn, or a
  callable the body applies at one site alone. A void that cannot be
  planted so gets no plan, and an unsupported void the entry cannot reach
  gets an opaque symbol instead. A stylesheet that includes this one says
  what a void holds through "eo:holds" and "eo:carrier".
  -->
  <!--
  Whether a void holds a carrier or a formation whose voids can all be
  planted. An inferred type can refer to itself, so one chain of inputs
  must not visit the same formation twice.
  -->
  <xsl:function name="eo:plantable" as="xs:boolean">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="eo:plantable($holds, $path, ())"/>
  </xsl:function>
  <xsl:function name="eo:plantable" as="xs:boolean">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="seen" as="element(o)*"/>
    <xsl:variable name="carrier" select="eo:carrier($holds)"/>
    <xsl:variable name="formation" select="eo:held($holds, $path) except $seen"/>
    <xsl:sequence select="if ($carrier = 'tuple') then exists(eo:tuple()) else $carrier != '' or exists($formation) and (every $void in eo:voids($formation) satisfies eo:plantable(eo:holds($holds, string($void/@name)), $path || '.' || $void/@name, ($seen, $formation)))"/>
  </xsl:function>
  <!-- The tuple interface exposes each stored field through one direct alias. -->
  <xsl:function name="eo:tuple" as="element(field)*" cache="yes">
    <xsl:variable name="tuple" select="($eo:sources ! key('eo:written', 'Φ.tuple', document(.)))[eo:formation(.)]"/>
    <xsl:variable name="voids" select="$tuple/o[@base = '∅'][@name != 'ρ']"/>
    <xsl:variable name="names" select="('length', 'head', 'tail')"/>
    <xsl:variable name="fields" as="element(field)*">
      <xsl:for-each select="$names">
        <xsl:variable name="alias" select="."/>
        <xsl:variable name="void" select="$voids[eo:aliases(.., @name) = $alias]"/>
        <xsl:if test="count($void) = 1">
          <field as="{$void/@name}" name="{$alias}"/>
        </xsl:if>
      </xsl:for-each>
    </xsl:variable>
    <xsl:sequence select="$fields[count($tuple) = 1 and count($tuple/o[@base = '∅']) = count($names) and count(distinct-values($fields/@as)) = count($names)]"/>
  </xsl:function>
  <!--
  A callable void can be planted when the body applies it at a single site.
  This keeps two distinct calls from sharing the same symbolic application.
  Dealpha supplies names for positional arguments which inference resolves.
  The facts keep the original argument positions for rendering.
  -->
  <xsl:function name="eo:callable" as="xs:string*" cache="yes">
    <xsl:param name="void" as="element(o)"/>
    <xsl:if test="$void/@name != 'ρ'">
      <xsl:variable name="base" select="'ξ.' || $void/@name"/>
      <xsl:variable name="body" select="$void/../o[@name = 'φ']"/>
      <xsl:variable name="use" select="($void/..//o[starts-with(@base, 'ξ.')][tokenize(@base, '\.') = $void/@name])[last() = 1]"/>
      <xsl:if test="$use/@base = $base and ($use/ancestor-or-self::o intersect $body) and $use/ancestor::o[eo:formation(.)][1] is $void/..">
        <xsl:sequence select="eo:application($use)"/>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:application" as="xs:string*">
    <xsl:param name="use" as="element(o)?"/>
    <xsl:variable name="bindings" select="$use/o ! eo:binding(.)"/>
    <xsl:sequence select="$bindings[count($bindings) = count($use/o) and (every $binding in $bindings satisfies starts-with($binding, 'v🌵'))]"/>
  </xsl:function>
  <xsl:function name="eo:binding" as="xs:string?">
    <xsl:param name="argument" as="element(o)"/>
    <xsl:sequence select="key('eo:argument', $argument/@loc, $eo:facts)[1] ! ($argument/@as || ':' || @n)"/>
  </xsl:function>
  <!--
  A body that returns one input or member needs no mock of its parent.
  Plant the entire returned object as a symbol and keep the original lookup.
  -->
  <xsl:function name="eo:direct" as="xs:string?" cache="yes">
    <xsl:param name="formation" as="element(o)"/>
    <xsl:variable name="path" select="$formation/o[@name = 'φ'][empty(o)]/@base[starts-with(., 'ξ.')] ! substring-after(., 'ξ.')"/>
    <xsl:variable name="parts" select="tokenize($path, '\.')"/>
    <xsl:variable name="voids" select="eo:voids($formation)"/>
    <xsl:variable name="root" select="$voids[@name = $parts[1]][1]"/>
    <xsl:variable name="holds" select="eo:holds(string($formation/@loc), string($parts[1]))"/>
    <xsl:variable name="member" select="tokenize(replace($path, '^(ρ\.)+', ''), '\.')"/>
    <xsl:if test="exists($root) and empty($member[. = ('ρ', 'φ', 'λ')]) and ((some $void in $voids satisfies not(eo:plantable(eo:holds(string($formation/@loc), string($void/@name)), string($void/@name)))) or (eo:carrier($holds) = '' and (count($parts) = 1 or exists(eo:members($root)))))">
      <xsl:sequence select="$path"/>
    </xsl:if>
  </xsl:function>
  <!--
  The paths read off a complex input. Only direct uses in its own body
  are represented. Distinct paths avoid sharing independent reads or
  using a fabricated object both as a value and as a container.
  -->
  <xsl:function name="eo:members" as="element(member)*" cache="yes">
    <xsl:param name="void" as="element(o)"/>
    <xsl:if test="$void/@name != 'ρ'">
      <xsl:variable name="body" select="$void/../o[@name = 'φ']"/>
      <xsl:variable name="base" select="'ξ.' || $void/@name"/>
      <xsl:variable name="uses" select="$void/..//o[starts-with(@base, 'ξ.')][tokenize(@base, '\.') = $void/@name]"/>
      <xsl:variable name="members" select="$uses[starts-with(@base, $base || '.')][ancestor-or-self::o intersect $body][ancestor::o[eo:formation(.)][1] is $void/..] ! eo:member(.)"/>
      <xsl:variable name="paths" select="$members/@path ! string(.)"/>
      <xsl:if test="count($uses) = count(distinct-values($paths)) and (every $path in $paths satisfies not(some $other in $paths satisfies starts-with($other, $path || '.')))">
        <xsl:sequence select="$members"/>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <!-- The type of a read, or of the target when the expression applies a method. -->
  <xsl:function name="eo:member" as="element(member)?">
    <xsl:param name="use" as="element(o)"/>
    <xsl:variable name="read" select="key('eo:read', $use/@loc, $eo:facts)[1]"/>
    <xsl:variable name="path" select="substring-after($use/@base, 'ξ.')"/>
    <xsl:variable name="target" select="if ($use/o) then replace($path, '\.[^.]+$', '') else $path"/>
    <xsl:variable name="parts" select="tokenize($target, '\.')"/>
    <xsl:variable name="at" select="if ($use/o) then $read/@of else $read/@id"/>
    <xsl:variable name="type" select="eo:exact(string($at))"/>
    <xsl:variable name="row" select="key('eo:row', $at, $eo:answers)"/>
    <xsl:if test="count($parts) gt 1 and empty($parts[. = ('ρ', 'φ', 'λ')]) and key('eo:read', $at, $eo:facts)/@name = $parts[last()] and eo:carrier(string($type)) = ('number', 'string', 'bytes', 'bool') and empty($row/(terminator | set/terminator))">
      <member path="{$target}" type="{$type}"/>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:fallback" as="element(plant)?" cache="yes">
    <xsl:param name="void" as="element(o)"/>
    <xsl:variable name="name" select="string($void/@name)"/>
    <xsl:variable name="body" select="$void/../o[@name = 'φ']"/>
    <xsl:variable name="uses" select="$void/..//o[starts-with(@base, 'ξ.')][tokenize(@base, '\.') = $name]"/>
    <xsl:if test="$name != 'ρ' and exists($uses) and empty($body/descendant-or-self::o[@base = 'ξ'])">
      <xsl:variable name="members" select="$uses[ancestor-or-self::o intersect $body][ancestor::o[eo:formation(.)][1] is $void/..][tokenize(@base, '\.')[2] = $name] ! eo:leaf(.)"/>
      <xsl:variable name="paths" select="distinct-values($members/@path)"/>
      <xsl:variable name="mixed" select="$paths = $name and count($paths) gt 1"/>
      <xsl:variable name="locals" select="$body/descendant-or-self::o[starts-with(@base, 'ξ.')][not(tokenize(@base, '\.')[2] = eo:voids($void/..)/@name)]"/>
      <xsl:variable name="isolated" select="empty(($void/../o[@name = 'ρ'], $body//o[eo:formation(.)], $locals))"/>
      <xsl:if test="count($members) = count($uses) and count($members[@path != $name]) = count($paths[. != $name]) and (not($mixed) or $isolated)">
        <xsl:choose>
          <xsl:when test="$mixed">
            <plant carrier="structure" mixed="">
              <xsl:sequence select="eo:structure($members[@path != $name], $name)/field"/>
              <field name="whole🌵">
                <xsl:sequence select="eo:structure($members[@path = $name], $name)"/>
              </field>
            </plant>
          </xsl:when>
          <xsl:otherwise>
            <xsl:sequence select="eo:structure($members, $name)"/>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:leaf" as="element(member)?">
    <xsl:param name="use" as="element(o)"/>
    <xsl:variable name="path" select="substring-after($use/@base, 'ξ.')"/>
    <xsl:variable name="parts" select="tokenize($path, '\.')"/>
    <xsl:variable name="read" select="key('eo:read', $use/@loc, $eo:facts)[@name = $parts[last()]]"/>
    <xsl:variable name="row" select="key('eo:row', $read/@id, $eo:answers)"/>
    <xsl:variable name="labels" select="eo:labels($row)"/>
    <xsl:if test="empty($use/o) and count($parts) le 2 and empty($parts[. = ('ρ', 'φ', 'λ')])">
      <xsl:choose>
        <xsl:when test="count($parts) = 2 and empty($use/@as) and $use/../@base = '.if' and eo:exact(string($read/@id)) = 'Φ.bool'">
          <member path="{$path}" type="Φ.bool"/>
        </xsl:when>
        <xsl:when test="(starts-with($use/../@base, 'Φ.') or (count($parts) = 1 and $use/../@base = '.if' and $use/@as = ('v🌵left', 'v🌵right'))) and starts-with(eo:binding($use), 'v🌵') and exists($labels) and empty($row/(unknown | set/unknown)) and (every $label in $labels satisfies $label/self::is and eo:carrier(string($label/@loc)) = '')">
          <member path="{$path}"/>
        </xsl:when>
      </xsl:choose>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:structure" as="element(plant)">
    <xsl:param name="members" as="element(member)+"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:variable name="leaf" select="$members[@path = $path]"/>
    <xsl:choose>
      <xsl:when test="exists($leaf[not(@type)])">
        <plant carrier="object">
          <sym path="{$path}" carrier="object"/>
        </plant>
      </xsl:when>
      <xsl:when test="exists($leaf/@type)">
        <xsl:sequence select="eo:plant(string($leaf/@type), $path)"/>
      </xsl:when>
      <xsl:otherwise>
        <plant carrier="structure">
          <xsl:for-each-group select="$members" group-by="substring-before(substring-after(@path, $path || '.') || '.', '.')">
            <field name="{current-grouping-key()}">
              <xsl:sequence select="eo:structure(current-group(), $path || '.' || current-grouping-key())"/>
            </field>
          </xsl:for-each-group>
        </plant>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <xsl:function name="eo:held" as="element(o)?" cache="yes">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="eo:held($holds, $path, false())"/>
  </xsl:function>
  <xsl:function name="eo:held" as="element(o)?" cache="yes">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="partial" as="xs:boolean"/>
    <xsl:variable name="parent" select="tokenize($path, '\.')[last()] = 'ρ'"/>
    <xsl:if test="$holds != '' and eo:carrier($holds) = ''">
      <xsl:sequence select="($eo:sources ! key('eo:written', $holds, document(.)))[eo:formation(.)] [$parent or (eo:walkable(eo:path(.)) and (eo:accessible(.) or ($partial and exists(eo:voids(.)[@name != 'ρ'][eo:access(.., @name)]))))][1]"/>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:accessible" as="xs:boolean" cache="yes">
    <xsl:param name="formation" as="element(o)"/>
    <xsl:variable name="voids" select="eo:voids($formation)[@name != 'ρ']"/>
    <xsl:sequence select="exists($voids) and (every $void in $voids satisfies exists(eo:access($formation, $void/@name)))"/>
  </xsl:function>
  <xsl:function name="eo:access" as="attribute()?">
    <xsl:param name="formation" as="element(o)"/>
    <xsl:param name="name" as="attribute()"/>
    <xsl:variable name="aliases" select="eo:aliases($formation, $name)[not(. = ('ρ', 'λ'))]"/>
    <xsl:sequence select="($aliases[. != 'φ'], $aliases)[1]"/>
  </xsl:function>
  <!--
  The plan for one void: what is planted in it and which symbols that
  planting spends, or nothing when it cannot be planted. A carrier is
  planted as the library shapes that datum, and a tuple as its three
  voids. The symbols of a tuple are reached through "length", "head" and
  "tail", the attributes that give those voids to a reader outside the
  tuple, such as an atom. A declared "ρ" that holds a formation of the
  build is planted as that formation, the way its own entry would be:
  a dispatch off what is planted in its "ρ", when it declares one, with
  what is planted in its other voids, which are reached through this "ρ".
  An unsupported void the entry cannot reach is filled with an opaque
  symbol the renderer checks for accidental use.
  -->
  <xsl:function name="eo:plant" as="element()?">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="eo:plant($holds, $path, ())"/>
  </xsl:function>
  <xsl:function name="eo:plant" as="element()?">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="unused" as="element(o)*"/>
    <xsl:sequence select="eo:plant($holds, $path, $unused, (), ())"/>
  </xsl:function>
  <!--
  Opaque fields only help when the mock also supplies usable data.
  An entry with a partial parent needs a lexical read of a planted field
  or a symbolic application.
  -->
  <xsl:function name="eo:partial" as="element(plant)?" cache="yes">
    <xsl:param name="void" as="element(o)"/>
    <xsl:variable name="name" select="string($void/@name)"/>
    <xsl:variable name="body" select="$void/../o[@name = 'φ']"/>
    <xsl:variable name="plant" select="eo:plant(eo:holds(string($void/../@loc), $name), $name, (), (), $body)"/>
    <xsl:variable name="fields" select="$plant/descendant-or-self::plant[@carrier = 'formation']/arg[plant//sym[@carrier = ('number', 'string', 'bytes', 'bool')]]/@loc"/>
    <xsl:sequence select="$plant[exists(.//sym[@carrier = 'callable']) or (exists($fields) and ($name != 'ρ' or eo:dependencies($body)/@loc = $fields))]"/>
  </xsl:function>
  <xsl:function name="eo:plant" as="element()?">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="unused" as="element(o)*"/>
    <xsl:param name="seen" as="element(o)*"/>
    <xsl:param name="body" as="element(o)?"/>
    <xsl:variable name="partial" select="exists($body)"/>
    <xsl:variable name="carrier" as="xs:string" select="eo:carrier($holds)"/>
    <xsl:variable name="formation" as="element(o)?" select="eo:held($holds, $path, $partial) except $seen"/>
    <xsl:choose>
      <xsl:when test="exists($formation) and ($partial or eo:plantable($holds, $path) or exists($unused))">
        <xsl:variable name="voids" as="element(o)*" select="eo:voids($formation)"/>
        <xsl:variable name="rho" as="element()?" select="$voids[@name = 'ρ'] ! eo:plant(eo:holds($holds, 'ρ'), $path || '.ρ', $unused, ($seen, $formation), $body)"/>
        <xsl:if test="empty($voids[@name = 'ρ']) or exists($rho)">
          <plant carrier="formation" loc="{$holds}" input="{$path}">
            <xsl:if test="$partial">
              <xsl:attribute name="partial"/>
            </xsl:if>
            <xsl:if test="exists($rho)">
              <parent>
                <xsl:sequence select="$rho"/>
              </parent>
            </xsl:if>
            <xsl:for-each select="$voids[not(@name = 'ρ')]">
              <xsl:variable name="parent" select="tokenize($path, '\.')[last()] = 'ρ'"/>
              <xsl:variable name="field" select="@name[not($parent) or . = eo:payload($formation)]"/>
              <xsl:variable name="alias" select="($field ! eo:access($formation, .))[not($parent and . = 'φ')]"/>
              <xsl:variable name="plant" select="if ((. intersect $unused) or ($partial and not($parent) and empty($alias))) then () else eo:plant(eo:holds($holds, string(@name)), $path || '.' || ($alias, @name)[1], (), ($seen, $formation), $body)"/>
              <arg name="{@name}" loc="{@loc}">
                <xsl:choose>
                  <xsl:when test="exists($plant)">
                    <xsl:sequence select="$plant"/>
                  </xsl:when>
                  <xsl:when test="$partial and matches($path, '^ρ(\.ρ)*$') and exists(eo:parent-call($body, ., $path || '.' || @name))">
                    <xsl:sequence select="eo:parent-call($body, ., $path || '.' || @name)"/>
                  </xsl:when>
                  <xsl:when test="$partial or (. intersect $unused)">
                    <plant carrier="unused">
                      <sym path="{$path}.{@name}" carrier="unused"/>
                    </plant>
                  </xsl:when>
                </xsl:choose>
              </arg>
            </xsl:for-each>
          </plant>
        </xsl:if>
      </xsl:when>
      <xsl:when test="$carrier = ('number', 'string', 'bytes', 'bool')">
        <plant carrier="{$carrier}">
          <sym path="{$path}" carrier="{$carrier}"/>
        </plant>
      </xsl:when>
      <xsl:when test="$carrier = 'tuple'">
        <xsl:if test="exists(eo:tuple())">
          <plant carrier="tuple" base="Φ.tuple">
            <xsl:for-each select="eo:tuple()">
              <xsl:variable name="type" select="map {'length': 'number', 'head': 'object', 'tail': 'tuple'}(string(@name))"/>
              <arg name="{@as}">
                <plant carrier="{if ($type = 'number') then $type else 'object'}">
                  <sym path="{$path}.{@name}" carrier="{$type}"/>
                </plant>
              </arg>
            </xsl:for-each>
          </plant>
        </xsl:if>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!--
  A parent can store a callable input as well. Its application must
  still have a single known site in the entry body itself.
  -->
  <xsl:function name="eo:parent-call" as="element(plant)?" cache="yes">
    <xsl:param name="body" as="element(o)?"/>
    <xsl:param name="void" as="element(o)"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:variable name="uses" select="eo:dependencies($body)/descendant-or-self::o[starts-with(@base, 'ξ.')][eo:definition(.) is $void]"/>
    <xsl:if test="count($uses) = 1 and $uses/@base = ('ξ.' || $path) and ($uses/ancestor-or-self::o intersect $body) and $uses/ancestor::o[eo:formation(.)][1] is $body/..">
      <xsl:sequence select="eo:closure($path, eo:application($uses))"/>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:closure" as="element(plant)?">
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="bindings" as="xs:string*"/>
    <xsl:if test="exists($bindings)">
      <plant carrier="callable">
        <sym path="{$path}" carrier="callable"/>
        <xsl:for-each select="$bindings">
          <parameter name="{substring-before(., ':')}" binding="{.}"/>
        </xsl:for-each>
      </plant>
    </xsl:if>
  </xsl:function>
</xsl:stylesheet>
