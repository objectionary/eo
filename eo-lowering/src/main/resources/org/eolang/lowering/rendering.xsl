<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:err="http://www.w3.org/2005/xqt-errors" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo err map xs" id="rendering" version="3.0">
  <!--
  Here the protocol of one entry becomes the Java class of one atom. The
  input is the protocol phino wrote for that entry, and the output is either
  "atom", holding the path of the file under the directory of generated
  sources, the Java to put there, and how many voids it reads, statements it
  computes, and conditions it forks on, or "taint", holding why there is none.
  The protocol is the run of the entry, written as a tree. A run forks
  where a λ function branches on a value nobody worked out. phino morphs
  both sides first, and when they come to one term up to their symbols it
  joins them into a fresh symbol that stands for either, and the run goes
  on as one. Otherwise the run splits at the fork into two flows, and the
  record of the fork holds both: its left side holds what the flow that
  takes the left side did from the fork on, to the end of the run, and its
  right side the same for the other flow. A fork a flow meets inside a side
  is nested inside that side the same way, and a fork on a condition the
  flow decided before only says which side it takes again. The blocks the
  fork sat inside, the firings of λ functions, the dataizations and the
  morphs, close inside each side, where their records after the fork stand
  one after another, innermost block first. So a leaf of the tree, which
  is a side no fork splits, or the whole run when nothing forked, is one
  way the run went, named by the decisions of the forks above it, and the
  tree is a tree of ifs. The lambda of the atom is that tree: every if
  asks the condition of one fork, and every leaf of the tree returns what its flow came to, or throws
  the message its flow stopped at, when the side the flow took is a copy of
  "throw", which every "T" became before the world was merged. A flow that
  came to neither a root nor a throw makes the entry a taint, and so does
  a side phino never ran, as when it cuts the flows, and so does a throw
  whose message is no string literal.
  The protocol says what fired and off which symbols, and every symbol but
  a symbolized one is a slot of the tree "_tree.xsl" builds: a void is read off the object the atom lives in,
  a minted symbol is the operation of its λ, or a field of the record its λ
  answered, when that λ is a call that answers one, a symbolized one is a literal
  in the place of every call, a joined one is an if that returns one branch
  or the other, or throws the message of the copy of "throw" that a side
  raised, or a failure when that side came to a bare ⊥, when phino took
  that side for the terminator, unless both branches are the same constant,
  which is a literal in the place of every call then, and a deferred one is
  the copy of an object of the entry,
  or of an object a record of the protocol spells out, with
  its arguments bound, which phino left for the run to work out. A copy
  of the fork an atom answers inside a bool is an if on the condition of
  the fork, which returns the side the condition takes. A loop
  phino cut gets no symbol, so a flow that met one makes the entry a taint.
  The copy is made where phino defers it, and dataized only where a λ reads
  it as an operand, since phino read it as data right there. The root of a flow is
  returned inside the object the protocol names around it, when the answer
  of the morph of the body is an object of the world applied to its "φ"
  alone, since such an object dataizes through its "φ" and the data of the
  root is the data of that "φ": a string, for example, is "Φ.string" applied
  to its bytes again, and a number is what "Data.ToPhi" makes of its double.
  Otherwise the root is returned as the object it is when it is a void or
  a copy, and bare when it is data the atom computed or a constant the flow
  came down to. Bare data loses the object around it, so then the tables of
  "eo:infer" are asked what the body returns, and an entry whose body is
  not a number, a bool or bytes is a taint: a string would lose every
  attribute of its own, and so would an "i16". Nothing is computed before a
  reader asks for it, so what one flow alone needs is computed on that flow
  alone, and the branch of a joined symbol that its condition does not take
  is never computed at all. An entry whose protocol defines one
  symbol twice is a taint, since phino promises to mint every symbol once
  and the atom could not tell which of the two values a reader of the symbol
  means.
  The tree goes through a few stylesheets, one concern each, before any Java
  is written. "_names.xsl" takes out the slots that only rename a value,
  "_levels.xsl" and "_helpers.xsl" turn a loop phino cut into a Java method
  that calls itself, "_repeats.xsl" does the same with a stub that fires
  inside its own formation, "_lending.xsl" lets that method take what the atom of
  the parent computes already, "_shapes.xsl" finds the work of a nameless
  helper in the atom of another entry and calls the helper there, "_placing.xsl" decides which slot is a local variable,
  which is a private method, and which stands right where it is read,
  "_signs.xsl" spells what is multiplied by minus one as a difference or a negation,
  "_choices.xsl" finds an atom whose readers may share the object it chooses, and
  "_printing.xsl" writes the Java, once. Nobody reads that Java back.
  A taint is raised as an error and caught once, at the top, since there is
  no half of an atom worth writing.
  The class is named by "_java-names.xsl", the same functions the transpiler
  names every class with, because the transpiler names every reference to
  the atom by that rule and javac finds the class only under that one name.
  -->
  <xsl:import href="/org/eolang/lowering/_java-names.xsl"/>
  <xsl:include href="/org/eolang/lowering/_returns.xsl"/>
  <xsl:include href="/org/eolang/lowering/_protocol.xsl"/>
  <xsl:include href="/org/eolang/lowering/_flows.xsl"/>
  <xsl:include href="/org/eolang/lowering/_roots.xsl"/>
  <xsl:include href="/org/eolang/lowering/_applications.xsl"/>
  <xsl:include href="/org/eolang/lowering/_doubles.xsl"/>
  <xsl:include href="/org/eolang/lowering/_forks.xsl"/>
  <xsl:include href="/org/eolang/lowering/_copies.xsl"/>
  <xsl:include href="/org/eolang/lowering/_operations.xsl"/>
  <xsl:include href="/org/eolang/lowering/_literals.xsl"/>
  <xsl:include href="/org/eolang/lowering/_tree.xsl"/>
  <xsl:include href="/org/eolang/lowering/_names.xsl"/>
  <xsl:include href="/org/eolang/lowering/_signs.xsl"/>
  <xsl:include href="/org/eolang/lowering/_placing.xsl"/>
  <xsl:include href="/org/eolang/lowering/_levels.xsl"/>
  <xsl:include href="/org/eolang/lowering/_repeats.xsl"/>
  <xsl:include href="/org/eolang/lowering/_helpers.xsl"/>
  <xsl:include href="/org/eolang/lowering/_lending.xsl"/>
  <xsl:include href="/org/eolang/lowering/_shapes.xsl"/>
  <xsl:include href="/org/eolang/lowering/_choices.xsl"/>
  <xsl:include href="/org/eolang/lowering/_printing.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- The number of the entry, the one "entries.tsv" gives it. -->
  <xsl:param name="number" as="xs:string" select="''"/>
  <!-- The locator of the formation of the entry. -->
  <xsl:param name="locator" as="xs:string" select="''"/>
  <!-- The locator of the top object of the source the formation is in. -->
  <xsl:param name="top" as="xs:string" select="''"/>
  <!-- The XMIR of that source, as a URI. -->
  <xsl:param name="source" as="xs:string" select="''"/>
  <xsl:param name="sources" as="xs:string" select="''"/>
  <!-- The table of voids the planting wrote, as a URI. -->
  <xsl:param name="voids" as="xs:string" select="''"/>
  <!-- The table of stubs the planting wrote, as a URI. -->
  <xsl:param name="stubs" as="xs:string" select="''"/>
  <!--
  The operations of the rows whose formations were rendered before this
  entry and fold, each as a "fold" element with its λ, the Java type it
  computes, the Java types of its operands, and its value inside, the way
  "_tree.xsl" builds it, with a hole for every operand.
  -->
  <xsl:param name="folds" as="xs:string" select="''"/>
  <xsl:param name="closures" as="xs:string" select="''"/>
  <xsl:variable name="eo:closures" select="if ($closures = '') then () else parse-xml($closures)/closures/closure"/>
  <!-- The static methods the atom of the parent of the entry lends, each as a "lent" element. -->
  <xsl:param name="loans" as="xs:string" select="''"/>
  <xsl:variable name="eo:loans" select="if ($loans = '') then () else parse-xml($loans)/loans/lent"/>
  <!-- Whether the atom of another entry calls the static method "eo:offered" gives this one. -->
  <xsl:param name="asked" as="xs:string" select="''"/>
  <!--
  Whether the Java of the atom is laid out tersely: no comments, no empty
  lines, and two spaces of indentation, for atoms that are read or
  measured by size.
  -->
  <xsl:param name="terse" as="xs:boolean" select="false()"/>
  <!--
  The directory with the tables of "eo:infer", as a URI, which holds
  "facts.xml" and "answers.xml". The tables are opened only when the root
  of a flow is data, since the tables of eo-runtime are large and nothing
  else asks about the body.
  -->
  <xsl:param name="inference" as="xs:string" select="''"/>
  <xsl:variable name="eo:entry-formation" as="element(o)?" select="(doc($source)//o[@loc = $locator])[1]"/>
  <xsl:variable name="eo:tables" as="xs:string" select="if (ends-with($inference, '/')) then $inference else concat($inference, '/')"/>
  <xsl:variable name="eo:facts" as="document-node()" select="document(concat($eo:tables, 'facts.xml'))"/>
  <xsl:variable name="eo:answers" as="document-node()" select="document(concat($eo:tables, 'answers.xml'))"/>
  <xsl:variable name="eo:cactoos" select="'🌵'"/>
  <xsl:variable name="eo:fork-sides" select="('left', 'right') ! concat(., $eo:cactoos)"/>
  <xsl:variable name="eo:alpha" select="'α'"/>
  <xsl:variable name="eo:phi" select="'φ'"/>
  <!-- The inputs of this entry, keyed by their symbol or their callable λ. -->
  <xsl:variable name="eo:inputs" as="map(xs:string, xs:string+)">
    <xsl:map>
      <xsl:for-each select="unparsed-text-lines($voids)[tokenize(., '&#9;')[2] = $number]">
        <xsl:variable name="cells" select="tokenize(., '&#9;')"/>
        <xsl:map-entry key="$cells[1]" select="subsequence($cells, 3)"/>
      </xsl:for-each>
    </xsl:map>
  </xsl:variable>
  <xsl:variable name="eo:callables" as="xs:string*" select="map:keys($eo:inputs)[$eo:inputs(.)[2] = 'callable']"/>
  <xsl:variable name="eo:voids" as="map(xs:string, xs:string+)" select="map:remove($eo:inputs, $eo:callables)"/>
  <!--
  The stubs of the table of operations the planting wrote for the formations
  of the world, by λ, each as the path of its formation and the name and
  the carrier of every operand it dataizes, with a colon between them.
  -->
  <xsl:variable name="eo:stubs" as="map(xs:string, xs:string+)">
    <xsl:map>
      <xsl:for-each select="unparsed-text-lines($stubs)[. != '']">
        <xsl:variable name="cells" select="tokenize(., '&#9;')"/>
        <xsl:map-entry key="$cells[1]" select="$cells[position() ge 3]"/>
      </xsl:for-each>
    </xsl:map>
  </xsl:variable>
  <!--
  The protocol, copied into a tree of the processor itself, since the
  input may be a DOM, where every step and every comparison of the order
  of two nodes is many times slower. The function "copy-of" is no help
  here, since what it gives may still read that DOM.
  -->
  <xsl:variable name="eo:doc" as="document-node()">
    <xsl:document>
      <xsl:copy-of select="/"/>
    </xsl:document>
  </xsl:variable>
  <!--
  The dataization of the entry, which is the whole run: phino morphs the
  entry, takes its "φ", morphs that, which is the body, and goes on until it
  comes down to data, which is the root.
  -->
  <xsl:variable name="eo:run" as="element()?" select="$eo:doc/protocol/dataize"/>
  <!--
  The answer of the morph of the body, or nothing: the morph that phino
  starts on the object the first box of the run binds, since that box takes
  the "φ" of the entry, which is the body.
  -->
  <xsl:variable name="eo:answer" as="element()?" select="$eo:run/morph[@at = $eo:run/boxed[1]/@meta]/morphed[last()]"/>
  <!--
  The meta of the copy the entry is, or nothing: the answer of the morph
  that phino starts the run with, on the entry itself.
  -->
  <xsl:variable name="eo:entry" as="xs:string?" select="$eo:run/morph[@at = $eo:run/@at]/morphed[last()]/@meta ! string(.)"/>
  <!-- The sign a decision is spelled with, for every side a fork may take. -->
  <xsl:variable name="eo:signs" as="map(xs:string, xs:string)" select="map {'left': '+', 'right': '-'}"/>
  <!--
  The leaves of the tree of ifs: every side of a fork that no fork splits
  again, and the run itself when nothing forked, by the place it ends at,
  which is all of the decisions above it spelled one after another.
  -->
  <xsl:variable name="eo:leaves" as="map(xs:string, element())" select="map:merge(for $leaf in ($eo:run | $eo:doc//forked[@on]/(left | right))[not(.//forked[@on])] return map {eo:place(eo:where($leaf)): $leaf}, map {'duplicates': 'use-first'})"/>
  <!-- The forks of the tree of ifs: for every place a flow forked at, the condition it forked on there. -->
  <xsl:variable name="eo:nodes" as="map(xs:string, xs:string)" select="map:merge($eo:doc//forked[@on] ! map {eo:place(eo:where(.)): string(@on)}, map {'duplicates': 'use-first'})"/>
  <xsl:template match="/">
    <rendered>
      <xsl:try>
        <xsl:variable name="timeout" select="($eo:doc//timeout)[1]"/>
        <xsl:if test="exists($timeout)">
          <xsl:sequence select="eo:taint('timeout', concat('The entry ', $number, ' ran out of ', $timeout/@limit, ' seconds at ', $timeout/@at))"/>
        </xsl:if>
        <xsl:sequence select="eo:unobserved()"/>
        <xsl:sequence select="eo:checked()"/>
        <xsl:if test="exists($eo:payload) and empty($eo:wrapper)">
          <xsl:sequence select="eo:taint('result', concat('The result of the entry ', $number, ' dataizes ', $eo:applied/@of, ' without preserving its input ', $eo:payload))"/>
        </xsl:if>
        <xsl:variable name="reached" select="eo:reached()"/>
        <xsl:for-each select="$eo:run//guarded">
          <xsl:variable name="guard" select="."/>
          <xsl:variable name="join" select="$eo:run[empty(.//forked[@on])] ! key('eo:joined', eo:root(.), $eo:doc)[1]"/>
          <xsl:if test="empty($join[eo:condition(.) = eo:condition($guard)][@terminator = eo:branch(., $guard/@terminator)][string(@raised) = string($guard/@raised)])">
            <xsl:sequence select="eo:taint('fork', concat('The entry ', $number, ' lost the guard on ', @on, ' that stops on the ', @terminator, ' side'))"/>
          </xsl:if>
        </xsl:for-each>
        <xsl:for-each select="($eo:doc//evaluate[@λ = $eo:callables]/minted[not(@symbol = $reached)])[1]">
          <xsl:sequence select="eo:taint('result', 'The entry ' || $number || ' lost the result of the application that minted ' || @symbol)"/>
        </xsl:for-each>
        <xsl:for-each select="$eo:doc//opaque[@symbol = $reached][$eo:voids(substring-before(@of, '.'))[2] = 'tuple'][exists(eo:returning())]">
          <xsl:sequence select="eo:taint('fork', concat('The result of the entry ', $number, ' depends on an unresolved branch on the tuple tail at ', @of))"/>
        </xsl:for-each>
        <xsl:variable name="tree" select="eo:named(eo:linked(eo:tree($reached)))"/>
        <xsl:variable name="java" select="eo:leveling($tree)"/>
        <atom file="{eo:file()}" voids="{count($reached[map:contains($eo:voids, .)])}" statements="{count($reached[exists(key('eo:minted', ., $eo:doc)) or exists(key('eo:joined', ., $eo:doc)) or exists(key('eo:deferred', ., $eo:doc))])}" branches="{map:size($eo:nodes) + count($reached[exists(key('eo:joined', ., $eo:doc))])}">
          <xsl:sequence select="$java[1]/(@numeric | @choice)"/>
          <xsl:value-of select="$java[1]"/>
        </atom>
        <xsl:sequence select="$java/(self::closure | self::lent)"/>
        <xsl:for-each select="distinct-values($tree//borrow/@asked)">
          <asked locator="{.}"/>
        </xsl:for-each>
        <xsl:sequence select="eo:fold()"/>
        <xsl:catch errors="eo:taint">
          <taint reason="{$err:value}">
            <xsl:value-of select="$err:description"/>
          </taint>
        </xsl:catch>
      </xsl:try>
    </rendered>
  </xsl:template>
  <!-- Stop the rendering, saying why the entry is a taint. -->
  <xsl:function name="eo:taint">
    <xsl:param name="reason" as="xs:string"/>
    <xsl:param name="why" as="xs:string"/>
    <xsl:sequence select="error(QName('https://www.eolang.org', 'eo:taint'), $why, $reason)"/>
  </xsl:function>
  <!-- The Java package of the atom. -->
  <xsl:function name="eo:package" as="xs:string">
    <xsl:variable name="package" select="string-join(doc($source)/object/metas/meta[head = 'package']/tail/text(), '')"/>
    <xsl:sequence select="if ($package = '') then 'org.eolang' else concat('org.eolang.', eo:package-name($package))"/>
  </xsl:function>
  <!--
  The names used in the atom's EO annotation. Under an anonymous argument,
  this uses the top object and the formations below the argument, so the atom
  of "Φ.true.φ.α0" is described as "true.φ".
  -->
  <xsl:function name="eo:names" as="xs:string*">
    <xsl:if test="empty($eo:entry-formation)">
      <xsl:sequence select="eo:taint('copy', concat('The formation ', $locator, ' is not inside ', $top))"/>
    </xsl:if>
    <xsl:variable name="argument" select="$eo:entry-formation/ancestor-or-self::o[not(@name)][1]"/>
    <xsl:variable name="named" select="$eo:entry-formation/ancestor-or-self::o[empty($argument) or ancestor::o[. is $argument]]"/>
    <xsl:sequence select="(tokenize($top, '\.')[last()][exists($argument)], $named/@name ! eo:spelled(string(.)), 'φ')"/>
  </xsl:function>
  <!-- The simple name of the class of the atom. -->
  <xsl:function name="eo:class" as="xs:string">
    <xsl:sequence select="if ($eo:entry-formation/ancestor-or-self::o[not(@name)]) then eo:lowered-atom($locator) else string-join(eo:names() ! eo:class-name(.), '$')"/>
  </xsl:function>
  <!-- The file of the atom, under the directory of generated sources. -->
  <xsl:function name="eo:file" as="xs:string">
    <xsl:sequence select="concat(replace(eo:package(), '\.', '/'), '/', eo:class(), '.java')"/>
  </xsl:function>
  <!--
  The atom of an entry whose run comes back to it, and its closure, when it
  has one, or the atom of an entry whose run never does.
  -->
  <xsl:function name="eo:leveling" as="element()+">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:variable name="repeating" select="eo:repeating($tree)"/>
    <xsl:variable name="flat" select="if (exists($repeating)) then $repeating else eo:flat($tree)"/>
    <xsl:variable name="level" select="if (exists($flat)) then () else eo:shallow($tree)"/>
    <xsl:sequence select="if (exists($flat)) then $flat else if (exists($level//next)) then eo:leveled($level) else eo:straight($tree)"/>
  </xsl:function>
  <!-- The atom of an entry whose run never comes back to it, and the methods it lends or offers. -->
  <xsl:function name="eo:straight" as="element()+">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:variable name="literate" select="eo:literate($tree)"/>
    <xsl:variable name="offered" select="if (exists($literate)) then () else eo:offered($tree)"/>
    <xsl:sequence select="if (exists($literate)) then $literate else if (exists($offered/self::java)) then $offered else (eo:plain($tree), $offered)"/>
  </xsl:function>
  <!--
  The atom that computes everything in its lambda and in the methods of
  its slots. The program runs the lambda again for every attribute it
  takes off the atom, so a slot that dataizes an object, or calls a
  helper, has a method, which keeps what it computed. An atom that only
  chooses an object, as "eo:choosing-only" tells, says so.
  -->
  <xsl:function name="eo:plain" as="element(java)">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:variable name="choice" select="eo:choosing-only($tree)"/>
    <xsl:variable name="placed" select="eo:placed(if ($choice) then eo:dispatching($tree) else $tree, eo:costly($tree))"/>
    <java>
      <xsl:if test="$choice">
        <xsl:attribute name="choice" select="true()"/>
      </xsl:if>
      <xsl:value-of select="eo:java(eo:stated($placed/tree/main/*, '        '), string-join($placed/tree/slot ! eo:method(., '    '), ''))"/>
    </java>
  </xsl:function>
  <!--
  The name of the local of the lambda that keeps the record a firing
  answered, after the first symbol it minted.
  -->
  <xsl:function name="eo:holder" as="xs:string">
    <xsl:param name="firing" as="element()"/>
    <xsl:sequence select="concat($firing/minted[1]/@symbol, '$record')"/>
  </xsl:function>
  <!--
  The records the method of a symbol takes as its parameters: the record
  its field is read off, or every record the symbols it reads take, in the
  order phino minted them. A method takes them from its caller, and the
  lambda, which every call starts from, keeps them all, so that every
  method of a field of one record reads the same object, and the system is
  called once for all of them.
  -->
  <xsl:function name="eo:params" as="xs:string*" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="firing" select="eo:recorded($symbol)"/>
    <xsl:sequence select="if (exists($firing)) then eo:holder($firing) else sort(distinct-values(eo:reads($symbol)[not(eo:constant(.))] ! eo:params(.)), (), function($h) { eo:serial(substring-before($h, '$')) })"/>
  </xsl:function>
</xsl:stylesheet>
