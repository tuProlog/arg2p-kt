import io.github.gciatto.kt.mpp.Plugins
import io.github.gciatto.kt.mpp.helpers.ProjectType
import org.gradle.jvm.toolchain.JavaLanguageVersion
import org.gradle.jvm.toolchain.JavaToolchainService
import org.jetbrains.kotlin.gradle.targets.js.ir.KotlinJsIrLink

plugins {
    alias(libs.plugins.ktMpp.helper)
    alias(libs.plugins.ktMpp.mavenPublish)
    alias(libs.plugins.ktMpp.npmPublish)
    alias(libs.plugins.ktMpp.multiplatform)
    alias(libs.plugins.gitSemVer)
    alias(libs.plugins.kover) apply false
    // the JDKs of the toolchains, for the Java runtime of arg2p (javaRuntime)
    `jvm-toolchains`
}

group = "it.unibo.tuprolog.argumentation"

val jvmVersion: String = libs.versions.jvm.get()

// A property reference built as a standalone statement, whose value is never used
val deadPropertyReference = Regex("""(?m)^([ \t]*)getPropertyCallableRef\([^;\n]*\);[ \t]*$""")

// A static import of a module of Node.js alone, `import { writeSync as writeSync, ... } from 'fs';` (kotlinx-io declares
// fs a @JsModule): an ES module resolves its imports as it loads, so in a browser (or a bundle for one) the whole of
// arg2p would fail to load
val nodeOnlyImport = Regex("""(?m)^import \{([^}]*)\} from '(fs|os|path)';""")

// The import as a lookup in Node.js, when there is one: elsewhere what uses the module fails when it is used
fun lazyNodeImport(match: MatchResult): String {
    val bindings =
        match.groupValues[1]
            .split(',')
            .map { it.trim() }
            .filter { it.isNotEmpty() }
            .joinToString(", ") { binding ->
                val (name, alias) = binding.split(" as ").map { it.trim() }.let { it.first() to it.last() }
                if (name == alias) name else "$name: $alias"
            }
    return "const { $bindings } = globalThis.process?.getBuiltinModule?.('${match.groupValues[2]}') ?? {};"
}

// A call of require in the code of 2p-kt, `require('os')` or `eval('require')('url')`, for a module of Node.js or one
// it depends on (sync-request): an ES module has no require, and bundlers take the call for an import to bundle
val requireCall = Regex("""eval\('require'\)|(?<![\w$.'"])require(?=\(')""")

// sync-request where Node.js is not (a browser, a worker): the same call, a synchronous XMLHttpRequest, so that 2p-kt reads
// URLs there too (the server allowing the page's origin); the body of an answer with an error status raises, as there
val browserSyncRequest =
    "(method, url) => { const request = new XMLHttpRequest(); request.open(method, url, false); request.send(); " +
        "return { statusCode: request.status, body: request.responseText, getBody() { " +
        "if (request.status === 0 || request.status >= 300) throw new Error('Server responded to ' + url + ' with ' + " +
        "(request.status || 'no answer')); return request.responseText; } }; }"

// require, as Node.js gives it to an ES module: elsewhere, sync-request as a browser can (browserSyncRequest), and what
// asks for another module fails when it does
val nodeRequire =
    "const __nodeRequire = globalThis.process?.getBuiltinModule?.('module')?.createRequire(import.meta.url) ?? " +
        "(name => { if (name === 'sync-request' && typeof XMLHttpRequest !== 'undefined') return $browserSyncRequest; " +
        "throw new Error(`\${name} is available in Node.js alone`); });\n"

// The calls of require going through Node.js (nodeRequire), but those in a string (code run elsewhere, as a worker)
fun nodeRequires(code: String): String {
    var replaced = false
    val patched =
        code.lines().joinToString("\n") { line ->
            requireCall.replace(line) { match ->
                val before = line.substring(0, match.range.first)
                val quoted = before.count { it == '"' } % 2 == 1 || before.count { it == '`' } % 2 == 1
                if (quoted) {
                    match.value
                } else {
                    replaced = true
                    "__nodeRequire"
                }
            }
        }
    return if (replaced) nodeRequire + patched else code
}

/**
 * The Prolog theory of each library, `prolog/theory.pl` and what it reads of a theory, `language/theory.pl`, beside its
 * main file, as a constant of the sources: `THEORY` in the package `prolog` of the library. A browser has no file to read
 * at run time, so every platform gets the text compiled in.
 */
abstract class EmbedPrologTheories : DefaultTask() {
    @get:Internal
    abstract val sources: DirectoryProperty

    @get:InputFiles
    @get:PathSensitive(PathSensitivity.RELATIVE)
    abstract val theories: ConfigurableFileCollection

    @get:OutputDirectory
    abstract val output: DirectoryProperty

    @TaskAction
    fun embed() {
        val root = sources.get().asFile
        val target = output.get().asFile
        target.deleteRecursively()
        theories.files.groupBy { it.parentFile.parentFile }.forEach { (library, files) ->
            val directory = library.relativeTo(root).invariantSeparatorsPath + "/prolog"
            val text =
                files
                    .sortedBy { it.parentFile.name != "prolog" }
                    .joinToString("\n") { it.readText().replace("\r\n", "\n").removeSuffix("\n") }
            // the most a constant of the JVM holds
            check(text.toByteArray().size <= 65535) { "The theory of $library is too large for a constant" }
            val literal =
                text
                    .replace("\\", "\\\\")
                    .replace("\"", "\\\"")
                    .replace("$", "\\$")
                    .replace("\n", "\\n")
                    .replace("\t", "\\t")
            target.resolve("$directory/Theory.kt").apply { parentFile.mkdirs() }.writeText(
                "package ${directory.replace('/', '.')}\n\ninternal const val THEORY: String = \"$literal\"\n",
            )
        }
    }
}

// The projects with Prolog modules: their theories compiled in with the rest of their sources
fun Project.embedPrologTheories(sourceSet: String): Provider<EmbedPrologTheories> {
    val sources = layout.projectDirectory.dir("src/$sourceSet/kotlin")
    return tasks.register<EmbedPrologTheories>("embedPrologTheories") {
        group = "build"
        description = "Compiles the Prolog theories of the modules (prolog/theory.pl) into constants"
        this.sources.set(sources)
        theories.from(fileTree(sources) { include("**/prolog/theory.pl", "**/language/theory.pl") })
        output.set(layout.buildDirectory.dir("generated/prologTheories/$sourceSet/kotlin"))
    }
}

listOf(":core", ":causality-solver").forEach { path ->
    project(path) {
        plugins.withId("org.jetbrains.kotlin.multiplatform") {
            val embed = embedPrologTheories("commonMain")
            extensions.configure<org.jetbrains.kotlin.gradle.dsl.KotlinMultiplatformExtension> {
                sourceSets.named("commonMain") { kotlin.srcDir(embed) }
            }
            tasks.matching { it.name == "prepareKotlinIdeaImport" }.configureEach { dependsOn(embed) }
        }
    }
}

project(":actor-solver") {
    plugins.withId("org.jetbrains.kotlin.jvm") {
        val embed = embedPrologTheories("main")
        extensions.configure<org.jetbrains.kotlin.gradle.dsl.KotlinJvmProjectExtension> {
            sourceSets.named("main") { kotlin.srcDir(embed) }
        }
        tasks.matching { it.name == "prepareKotlinIdeaImport" }.configureEach { dependsOn(embed) }
    }
}

allprojects {
    repositories {
        google()
        // Google's mirror of Maven Central, which limits the requests of the runners of CI (429); Central has what it lacks
        maven("https://maven-central.storage-download.googleapis.com/maven2/")
        mavenCentral {
            // (Node.js and Yarn are on neither: the Kotlin plugin has repositories of its own for them, asked after these)
            content {
                excludeGroup("org.nodejs")
                excludeGroup("com.yarnpkg")
            }
        }
    }

    // Gradle itself runs on the JDK set in gradle/gradle-daemon-jvm.properties,
    // while artifacts target (and tests run on) the JVM version from the catalog, unless -PtestJvm is provided.
    // The tests run the solvers of arg2p: resolution goes deep (the stack), the graphs are large (the heap)
    tasks.withType<Test>().configureEach {
        javaLauncher.set(
            project.extensions.getByType<JavaToolchainService>().launcherFor {
                languageVersion.set(JavaLanguageVersion.of(project.findProperty("testJvm")?.toString() ?: jvmVersion))
            },
        )
        maxHeapSize = project.property("jvmMaxHeapSize").toString()
        jvmArgs("-Xss${project.property("jvmStackSize")}")
    }

    // The JavaScript of every library of arg2p: ES modules (as bundlers, Node.js and Deno import them), the names of
    // the members kept (the npm package, the aggregate project, alone is published)
    plugins.withId("org.jetbrains.kotlin.multiplatform") {
        extensions.configure<org.jetbrains.kotlin.gradle.dsl.KotlinMultiplatformExtension> {
            js {
                compilations.all {
                    compileTaskProvider.configure {
                        compilerOptions.freeCompilerArgs.add("-Xir-minimized-member-names=false")
                    }
                }
                binaries.library()
                useEsModules()
            }
        }
    }
    tasks.withType<JavaCompile>().configureEach {
        options.release.set(jvmVersion.toInt())
    }

    // Kotlin/JS re-creates (and then discards) a property reference on every access to a delegated property,
    // e.g. `by lazy` (see KT-78124): in 2p-kt terms this dominates JS execution time, so dead references are removed.
    // The modules of Node.js are taken as the code runs, for it to load in browsers and bundles too (see nodeOnlyImport
    // and requireCall).
    tasks.withType<KotlinJsIrLink>().configureEach {
        doLast {
            destinationDirectory
                .get()
                .asFileTree
                .matching { include("**/*.js", "**/*.mjs") }
                .forEach { file ->
                    val original = file.readText()
                    val patched =
                        deadPropertyReference
                            .replace(original) { "${it.groupValues[1]}/* dead property reference removed */" }
                            .let { nodeOnlyImport.replace(it, ::lazyNodeImport) }
                            .let(::nodeRequires)
                    if (patched != original) file.writeText(patched)
                }
        }
    }
}

gitSemVer {
    buildMetadataSeparator.set("-")
}

multiProjectHelper {
    defaultProjectType = ProjectType.JS

    ktProjects(rootProject.path, ":engine", ":core", ":causality-solver", ":parallel", ":federation")
    jvmProjects(":actor-solver", ":lsp")
    // jsProjects()
    otherProjects(":doc", ":python", ":vscode", ":ui", ":plugins")

    val baseProjectTemplate =
        buildSet {
            add(Plugins.documentation)
            add(Plugins.versions)
            add(Plugins.linter)
        }

    ktProjectTemplate =
        buildSet {
            addAll(baseProjectTemplate)
            add(Plugins.multiplatform)
        }

    jvmProjectTemplate =
        buildSet {
            addAll(baseProjectTemplate)
            add(Plugins.jvmOnly)
        }

    jsProjectTemplate =
        buildSet {
            addAll(baseProjectTemplate)
            add(Plugins.jsOnly)
        }

    otherProjectTemplate =
        buildSet {
            add(Plugins.versions)
        }

    applyProjectTemplates()
}

// The version of arg2p (Arg2p.version()): the project version, the released one when CI builds a release
val generateVersion =
    tasks.register("generateVersion") {
        val version = project.version.toString()
        val output = layout.buildDirectory.dir("generated/version/kotlin")
        inputs.property("version", version)
        outputs.dir(output)
        doLast {
            output
                .get()
                .file("it/unibo/tuprolog/argumentation/Arg2pVersion.kt")
                .asFile
                .apply {
                    parentFile.mkdirs()
                    writeText(
                        "package it.unibo.tuprolog.argumentation\n\n" +
                            "// Generated by the build (generateVersion): the version of arg2p\n" +
                            "internal const val ARG2P_VERSION = \"$version\"\n",
                    )
                }
        }
    }

kotlin {
    js {
        // the declarations of the exported API for TypeScript (.d.ts), next to the JavaScript
        generateTypeScriptDefinitions()
    }

    sourceSets {
        commonMain {
            kotlin.srcDir(generateVersion)
            dependencies {
                api(project(":core"))
                api(project(":causality-solver"))
                api(project(":federation"))
            }
        }
    }
}

// The modules of the Java runtime of arg2p: jdeps on its jars and those of its servers (:lsp), with those the
// WebSockets and their TLS need, and java.sql for the JSON of the protocol
val runtimeModules =
    listOf(
        "java.base",
        "java.logging",
        "java.management",
        "java.naming",
        "java.net.http",
        "java.sql",
        "java.xml",
        "jdk.crypto.ec",
        "jdk.unsupported",
    )

// The Java runtime of arg2p, for this platform: the one the Python package and the extension of VS Code bundle (see
// pythonRuntime and vscodeRuntime)
tasks.register<Exec>("javaRuntime") {
    group = "build"
    description = "Makes the Java runtime of arg2p for this platform (build/runtime)"
    val jdk = javaToolchains.compilerFor { languageVersion.set(JavaLanguageVersion.of(jvmVersion)) }
    val output = layout.buildDirectory.dir("runtime")
    inputs.property("jvm", jvmVersion)
    inputs.property("modules", runtimeModules)
    outputs.dir(output)
    doFirst { delete(output) }
    executable(
        jdk
            .map {
                it.metadata.installationPath
                    .file("bin/jlink")
                    .asFile.absolutePath
            }.get(),
    )
    args(
        "--add-modules",
        runtimeModules.joinToString(","),
        "--strip-debug",
        "--no-header-files",
        "--no-man-pages",
        "--compress",
        "zip-6",
        "--output",
        output.get().asFile.absolutePath,
    )
}

// The npm package of arg2p, the only one (the modules it is made of are published on Maven alone): an ES module (see
// useEsModules) with every declaration of the API, and its declarations for TypeScript, as package.json tells Node.js,
// bundlers and TypeScript. Set once the project is evaluated, as kt-mpp configures the package after this. Its
// repository is the one its provenance names: npm refuses the package otherwise.
afterEvaluate {
    npmPublish {
        packages.configureEach {
            packageJson {
                main.set("arg2p.mjs")
                types.set("arg2p.d.mts")
                this["type"] = "module"
                this["exports"] =
                    mapOf(
                        "." to mapOf("types" to "./arg2p.d.mts", "import" to "./arg2p.mjs"),
                        "./package.json" to "./package.json",
                    )
                description.set(property("projectDescription").toString())
                homepage.set(property("projectHomepage").toString())
                license.set(property("projectLicense").toString())
                repository {
                    type.set("git")
                    url.set("git+${property("scmUrl")}.git")
                }
                bugs {
                    url.set(property("issuesUrl").toString())
                    email.set(property("issuesEmail").toString())
                }
                author {
                    name.set(property("developerPisanoName").toString())
                    email.set(property("developerPisanoEmail").toString())
                    url.set(property("developerPisanoUrl").toString())
                }
            }
        }
    }
}

// The coverage of the Kotlin code by the tests on the JVM (Kover), with -Pcoverage alone, as it instruments them: the
// code of core, of the causality and the parallel solver and of the API (commonMain is the code of JavaScript as
// well), in one report (build/reports/kover), and its total for a badge (koverBadge); with the coverage of the Prolog
// modules, as the documentation site publishes them (coverageReports)
val coverage = findProperty("coverage") != null
val covered = listOf(":engine", ":core", ":causality-solver", ":parallel", ":federation")

if (coverage) {
    apply(plugin = "org.jetbrains.kotlinx.kover")
    covered.forEach { project(it).apply(plugin = "org.jetbrains.kotlinx.kover") }
    dependencies { covered.forEach { "kover"(project(it)) } }

    tasks.register("koverBadge") {
        group = "verification"
        description = "Writes the coverage of the lines for a badge, as shields.io reads it (build/reports/kover/badge.json)"
        dependsOn("koverXmlReport")
        val report = layout.buildDirectory.file("reports/kover/report.xml")
        val badge = layout.buildDirectory.file("reports/kover/badge.json")
        inputs.file(report)
        outputs.file(badge)
        doLast {
            // the counter of the lines of the whole report, the last one
            val line = Regex("""<counter type="LINE" missed="(\d+)" covered="(\d+)"/>""").findAll(report.get().asFile.readText()).last()
            val (missed, hit) = line.destructured
            val share = 100 * hit.toInt() / (hit.toInt() + missed.toInt())
            val color =
                if (share >= 90) {
                    "brightgreen"
                } else if (share >= 75) {
                    "green"
                } else if (share >= 60) {
                    "yellow"
                } else {
                    "orange"
                }
            badge.get().asFile.writeText(
                "{\"schemaVersion\": 1, \"label\": \"Kotlin coverage\", \"message\": \"$share%\", \"color\": \"$color\"}\n",
            )
        }
    }

    tasks.register<Sync>("coverageReports") {
        group = "verification"
        description = "Gathers the coverage of the tests as the documentation site publishes it (build/reports/coverage)"
        dependsOn("koverHtmlReport", "koverBadge", ":core:jvmPrologCoverage")
        from(layout.buildDirectory.dir("reports/kover/html")) { into("kotlin") }
        from(layout.buildDirectory.file("reports/kover/badge.json")) { rename { "kotlin.json" } }
        from(project(":core").layout.buildDirectory.dir("reports/prolog-coverage")) {
            include("coverage.md", "badge.json")
            rename("coverage.md", "prolog.md")
            rename("badge.json", "prolog.json")
        }
        into(layout.buildDirectory.dir("reports/coverage"))
    }
}

// The Kotlin & JS reference in the style of the documentation site, each library described by its Module.md
allprojects {
    plugins.withId("org.jetbrains.dokka") {
        extensions.configure<org.jetbrains.dokka.gradle.DokkaExtension> {
            pluginsConfiguration.withType<org.jetbrains.dokka.gradle.engine.plugins.DokkaHtmlPluginParameters>().configureEach {
                customStyleSheets.from(rootProject.file("doc/dokka/site.css"))
                footerMessage.set("arg2p")
            }
            if (file("Module.md").exists()) dokkaSourceSets.configureEach { includes.from("Module.md") }
        }
    }
}

// The Kotlin & JS reference of the documentation site: the npm package with the libraries it is made of
dependencies {
    "dokka"(project(":core"))
    "dokka"(project(":causality-solver"))
    "dokka"(project(":parallel"))
    "dokka"(project(":federation"))
}

afterEvaluate {
    subprojects {
        version = rootProject.version
    }
}
