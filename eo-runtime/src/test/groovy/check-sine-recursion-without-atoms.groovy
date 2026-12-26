/**
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

import java.nio.file.Files
import java.nio.file.Path

Path folder = Files.createTempDirectory(basedir.toPath().resolve('target'), 'sine-validation-')
Files.createDirectories(folder.resolve('target/eo/42-lowering'))
assert new GroovyShell(new Binding([basedir: folder.toFile()])).evaluate(
    new File(basedir, 'src/test/groovy/check-sine-recursion.groovy')
) == null : 'Validation cannot require atoms when optional lowering is unavailable'
