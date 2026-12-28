package org.podval.tools.publish.gradle;

import org.podval.tools.publish.layout.SiteLayout;
import org.gradle.testkit.runner.BuildResult;
import org.gradle.testkit.runner.GradleRunner;
import org.gradle.testkit.runner.TaskOutcome;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

final class SitePublisherPluginTest {
  @TempDir
  Path projectDir;

  @Test
  void relativizeAndResolveTarget() {
    File source = new File("/tmp/site-src").getAbsoluteFile();
    File nested = new File(source, "_site");
    assertEquals("_site", SitePublisherPlugin.relativize(source, nested));
    assertEquals(nested.getAbsoluteFile(), SiteLayout.resolveTarget(source, "_site"));
    File abs = new File("/abs/out").getAbsoluteFile();
    assertEquals(abs, SiteLayout.resolveTarget(source, abs.getPath()));
    assertNull(SitePublisherPlugin.relativize(source, abs));
    assertEquals(
      List.of(
        "_site",
        "_site/**",
        "._site.site-publisher-staging",
        "._site.site-publisher-staging/**",
        "._site.site-publisher-previous",
        "._site.site-publisher-previous/**"
      ),
      SitePublisherPlugin.targetExcludes(source, nested)
    );
    assertEquals(List.of(), SitePublisherPlugin.targetExcludes(source, abs));
  }

  @Test
  void generateSiteAndServeSiteExistWithDetachedClasspath() throws IOException {
    writeProject(
      """
      plugins {
        id 'java'
        id 'org.podval.tools.site-publisher'
      }
      site {
        treatErrorsAsWarnings = true
        logLevel = 'INFO'
      }
      tasks.register('assertSitePublisher') {
        doLast {
          assert configurations.findByName('sitePublisher') != null
          assert !configurations.implementation.allDependencies.any { dep ->
            dep.group == 'org.podval.tools' && dep.name == 'org.podval.tools.publisher'
          }
          def gen = tasks.named('generateSite', JavaExec).get()
          def serve = tasks.named('serveSite', JavaExec).get()
          def pretty = tasks.named('prettyPrintSite', JavaExec).get()
          assert gen.mainClass.get() == 'org.podval.tools.publish.site.Site'
          assert serve.mainClass.get() == 'org.podval.tools.publish.site.Site'
          assert pretty.mainClass.get() == 'org.podval.tools.publish.site.Site'
          assert gen.outputs.files.files.any { it.name == '_site' }
          assert gen.inputs.hasInputs
          assert pretty.inputs.hasInputs
          def genArgs = gen.argumentProviders[0].asArguments().toList()
          def serveArgs = serve.argumentProviders[0].asArguments().toList()
          def prettyArgs = pretty.argumentProviders[0].asArguments().toList()
          assert genArgs.contains('--pretty-print=false')
          assert serveArgs.contains('--pretty-print=false')
          assert prettyArgs.contains('--pretty-print')
          assert prettyArgs.contains('--width=120')
          assert prettyArgs.contains('--sentence-per-line=true')
          assert !genArgs.any { it.startsWith('--width=') || it.startsWith('--sentence-per-line') }
          assert !serveArgs.any { it.startsWith('--width=') || it.startsWith('--sentence-per-line') }
          assert !prettyArgs.any { it == '--serve' || it.startsWith('--serve=') }
          def buildTask = tasks.named('build').get()
          def buildDeps = buildTask.taskDependencies.getDependencies(buildTask)
          assert buildDeps.every {
            it.name != 'generateSite' && it.name != 'serveSite' && it.name != 'prettyPrintSite'
          }
          def check = tasks.named('check').get()
          assert check.description == 'Runs all checks.'
          def checkDeps = check.taskDependencies.getDependencies(check)
          assert checkDeps.any { it.name == 'test' }
          assert checkDeps.any { it.is(gen) }
          assert checkDeps.every { it.name != 'serveSite' && it.name != 'prettyPrintSite' }
        }
      }
      """
    );

    BuildResult result = runner("assertSitePublisher").build();
    assertNotNull(result.task(":assertSitePublisher"));
    assertEquals(TaskOutcome.SUCCESS, result.task(":assertSitePublisher").getOutcome());
  }

  @Test
  void checkIsCreatedWhenAbsent() throws IOException {
    writeProject(
      """
      plugins {
        id 'org.podval.tools.site-publisher'
      }
      tasks.register('assertCheck') {
        doLast {
          def check = tasks.named('check').get()
          assert check.group == 'verification'
          assert check.description == 'Runs all checks.'
          def deps = check.taskDependencies.getDependencies(check)
          assert deps.any { it.name == 'generateSite' }
          assert deps.every { it.name != 'serveSite' && it.name != 'prettyPrintSite' }
          assert deps.size() == 1
          assert tasks.findByName('test') == null
          assert tasks.findByName('build') == null
          def gen = tasks.named('generateSite', JavaExec).get()
          assert gen.mainClass.get() == 'org.podval.tools.publish.site.Site'
        }
      }
      """
    );

    BuildResult result = runner("assertCheck").build();
    assertNotNull(result.task(":assertCheck"));
    assertEquals(TaskOutcome.SUCCESS, result.task(":assertCheck").getOutcome());
  }

  @Test
  void sitePluginThenJavaLeavesOneCheck() throws IOException {
    writeProject(
      """
      plugins {
        id 'org.podval.tools.site-publisher'
        id 'java'
      }
      tasks.register('assertCheck') {
        doLast {
          def checks = tasks.matching { it.name == 'check' }
          assert checks.size() == 1
          def check = checks.iterator().next()
          def deps = check.taskDependencies.getDependencies(check)
          assert deps.any { it.name == 'test' }
          assert deps.any { it.name == 'generateSite' }
        }
      }
      """
    );

    BuildResult result = runner("assertCheck").build();
    assertNotNull(result.task(":assertCheck"));
    assertEquals(TaskOutcome.SUCCESS, result.task(":assertCheck").getOutcome());
  }

  @Test
  void customTargetDirectoryNameIsTheGenerateSiteOutput() throws IOException {
    writeProject(
      """
      plugins {
        id 'org.podval.tools.site-publisher'
      }
      site {
        targetDirectoryName = 'out-site'
      }
      tasks.register('assertTarget') {
        doLast {
          def gen = tasks.named('generateSite', JavaExec).get()
          assert gen.outputs.files.files.any { it.name == 'out-site' }
        }
      }
      """
    );

    BuildResult result = runner("assertTarget").build();
    assertNotNull(result.task(":assertTarget"));
    assertEquals(TaskOutcome.SUCCESS, result.task(":assertTarget").getOutcome());
  }

  @Test
  void generateSiteTracksGitHeadOutsideANestedSourceDirectory() throws Exception {
    Path repo = projectDir;
    run(repo, "git", "init");
    run(repo, "git", "config", "user.email", "test@example.test");
    run(repo, "git", "config", "user.name", "Test");
    Files.createDirectories(repo.resolve("docs"));
    Files.writeString(repo.resolve("docs/_site_config.yml"), "title: test\n", StandardCharsets.UTF_8);
    Files.writeString(repo.resolve("README.md"), "one\n", StandardCharsets.UTF_8);
    run(repo, "git", "add", ".");
    run(repo, "git", "commit", "-m", "first");

    File gitDir = SitePublisherPlugin.findGitDir(repo.resolve("docs").toFile());
    assertNotNull(gitDir);
    assertTrue(SitePublisherPlugin.gitHeadInputs(repo.resolve("docs").toFile()).stream()
      .anyMatch(file -> file.getName().equals("HEAD")));

    Files.writeString(repo.resolve("README.md"), "two\n", StandardCharsets.UTF_8);
    run(repo, "git", "add", "README.md");
    run(repo, "git", "commit", "-m", "second");
    String headAfter = Files.readString(new File(gitDir, "HEAD").toPath(), StandardCharsets.UTF_8);
    assertTrue(headAfter.startsWith("ref:") || headAfter.trim().length() >= 40, headAfter);
  }

  @Test
  void configurationCacheOnHelp() throws IOException {
    writeProject(
      """
      plugins {
        id 'org.podval.tools.site-publisher'
      }
      """
    );

    BuildResult result = runner("help", "--configuration-cache").build();
    assertTrue(
      result.getOutput().contains("Configuration cache") || result.getOutput().contains("Reusing configuration cache"),
      result.getOutput()
    );
  }

  @Test
  void productionDefaultsFromEnvironmentAndTracksConfigurationCache() throws IOException {
    writeProject(
      """
      plugins {
        id 'org.podval.tools.site-publisher'
      }
      tasks.register('printProduction') {
        def prod = site.production
        doLast {
          println "SITE_PRODUCTION=${prod.get()}"
        }
      }
      """
    );
    java.util.Map<String, String> envFalse = new java.util.HashMap<>(System.getenv());
    envFalse.remove("SITE_PUBLISHER_PRODUCTION");
    BuildResult first = runner("printProduction", "--configuration-cache").withEnvironment(envFalse).build();
    assertTrue(first.getOutput().contains("SITE_PRODUCTION=false"), first.getOutput());

    BuildResult cached = runner("printProduction", "--configuration-cache").withEnvironment(envFalse).build();
    assertTrue(cached.getOutput().contains("Reusing configuration cache."), cached.getOutput());
    assertTrue(cached.getOutput().contains("SITE_PRODUCTION=false"), cached.getOutput());

    java.util.Map<String, String> envTrue = new java.util.HashMap<>(envFalse);
    envTrue.put("SITE_PUBLISHER_PRODUCTION", "TRUE");
    BuildResult prod = runner("printProduction", "--configuration-cache").withEnvironment(envTrue).build();
    assertTrue(prod.getOutput().contains("SITE_PRODUCTION=true"), prod.getOutput());
  }

  private void writeProject(String buildGradle) throws IOException {
    Files.writeString(
      projectDir.resolve("settings.gradle"),
      "rootProject.name = 'site-publisher-plugin-test'\n",
      StandardCharsets.UTF_8
    );
    Files.writeString(projectDir.resolve("build.gradle"), buildGradle, StandardCharsets.UTF_8);
    Files.writeString(
      projectDir.resolve("_site_config.yml"),
      "title: test\n",
      StandardCharsets.UTF_8
    );
  }

  private GradleRunner runner(String... arguments) {
    return GradleRunner.create()
      .withProjectDir(projectDir.toFile())
      .withPluginClasspath()
      .withArguments(arguments)
      .forwardOutput();
  }

  private static void run(Path directory, String... command) throws Exception {
    Process process = new ProcessBuilder(command)
      .directory(directory.toFile())
      .redirectErrorStream(true)
      .start();
    String output = new String(process.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    assertEquals(0, process.waitFor(), String.join(" ", command) + " failed: " + output);
  }
}
