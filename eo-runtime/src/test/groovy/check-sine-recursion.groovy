/**
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

File lowering = new File(basedir, 'target/eo').listFiles().find { File dir ->
    dir.name.endsWith('-lowering')
}
if (!lowering) {
    return
}
File atoms = lowering.listFiles().find { File dir -> dir.name.endsWith('-atoms') }
List<File> helpers = new File(atoms, 'org/eolang').listFiles().findAll { File file ->
    file.name.startsWith('EOnumber$EOsine$EOa$') && file.name.endsWith('$EOφ.java')
}
assert helpers.size() == 2
helpers.each { helper ->
    String java = helper.getText('UTF-8')
    assert java.readLines().any { String line ->
        line.contains('new Level(') && line.count(' + 1.0d') == 3
    }
    assert !java.contains('.take("plus")')
}
