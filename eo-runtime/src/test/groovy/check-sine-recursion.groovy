/**
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

File lowering = new File(basedir, 'target/eo').listFiles().find { it.name.endsWith('-lowering') }
if (!lowering) {
    return
}
File atoms = lowering.listFiles().find { it.name.endsWith('-atoms') }
List<File> helpers = new File(atoms, 'org/eolang').listFiles().findAll {
    it.name.startsWith('EOnumber$EOsine$EOa$') && it.name.endsWith('$EOφ.java')
}
assert helpers.size() == 2
helpers.each { helper ->
    String java = helper.getText('UTF-8')
    assert java.readLines().any { it.contains('new Level(') && it.count(' + 1.0d') == 3 }
    assert !java.contains('.take("plus")')
}
