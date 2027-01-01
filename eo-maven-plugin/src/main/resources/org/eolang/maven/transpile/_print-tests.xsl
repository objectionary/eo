<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" exclude-result-prefixes="eo" id="_print-tests" version="3.0">
  <!--
  Prints the methods that JUnit runs, one for each test. Each has a limit of time,
  if there is one at all, and a limit of memory. A part of "print-classes.xsl",
  which imports the names of Java for it.

  A test that must fail expects a failure of EO and nothing else. Otherwise a test
  that is out of time would pass too, because it ends with an exception as well.
  -->
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- How many seconds a test may run, where "0" means any time. -->
  <xsl:param name="deadline" select="'1'"/>
  <!-- How much memory a test may take, as in "-Xmx" of Java. -->
  <xsl:param name="maxmem" select="'1G'"/>
  <xsl:template match="class[test]" mode="imports" expand-text="yes">
    <xsl:text>
import java.util.concurrent.TimeUnit;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.api.extension.ExtendWith;
</xsl:text>
  </xsl:template>
  <xsl:template match="class" mode="imports"/>
  <xsl:template match="test" mode="method" expand-text="yes">
    <xsl:text>
    @Test
</xsl:text>
    <xsl:if test="$deadline != '0'">
      <xsl:text>    @Timeout(value = {$deadline}, unit = TimeUnit.SECONDS)
</xsl:text>
    </xsl:if>
    <xsl:text>    @Budget({eo:java-string($maxmem)})
    @ExtendWith({{Deadline.class, Maxmem.class}})
    void {@java}() {{
</xsl:text>
    <xsl:apply-templates select="@expects" mode="method"/>
    <xsl:text>    }}
</xsl:text>
  </xsl:template>
  <xsl:template match="@expects[.='true']" mode="method" expand-text="yes">
    <xsl:text>        Assertions.assertTrue(Dataized.bool(this.take({eo:java-string(../@name)})));
</xsl:text>
  </xsl:template>
  <xsl:template match="@expects[.='failure']" mode="method" expand-text="yes">
    <xsl:text>        Assertions.assertThrows(ExFailure.class, () -&gt; Dataized.bytes(this.take({eo:java-string(../@name)})));
</xsl:text>
  </xsl:template>
</xsl:stylesheet>
