package org.podval.tools.publish.gradle;

import org.podval.tools.publish.layout.SiteLayout;
import org.gradle.api.Plugin;
import org.gradle.api.Project;
import org.gradle.api.artifacts.Configuration;
import org.gradle.api.file.ConfigurableFileTree;
import org.gradle.api.file.DirectoryProperty;
import org.gradle.api.provider.Provider;
import org.gradle.api.tasks.JavaExec;
import org.gradle.api.tasks.PathSensitivity;
import org.gradle.jvm.toolchain.JavaLanguageVersion;
import org.gradle.jvm.toolchain.JavaLauncher;
import org.gradle.jvm.toolchain.JavaToolchainService;
import org.gradle.language.base.plugins.LifecycleBasePlugin;
import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

/**
 * Registers {@code generateSite} / {@code serveSite} / {@code prettyPrintSite} as {@link JavaExec} on a detached
 * {@code sitePublisher} configuration. Does not put the publisher on the consumer compile classpath.
 * {@code check} depends on {@code generateSite}.
 */
public final class SitePublisherPlugin implements Plugin<Project> {
  public static final String EXTENSION_NAME = "site";
  public static final String CONFIGURATION_NAME = "sitePublisher";
  public static final String GENERATE_TASK = "generateSite";
  public static final String SERVE_TASK = "serveSite";
  public static final String PRETTY_PRINT_TASK = "prettyPrintSite";
  public static final String MAIN_CLASS = "org.podval.tools.publish.site.Site";
  public static final String PUBLISHER_COORDINATE =
    "org.podval.tools:org.podval.tools.publisher:" + PublisherVersion.get();

  @Override
  public void apply(Project project) {
    project.getPluginManager().apply("jvm-toolchains");

    SiteExtension extension = project.getExtensions().create(EXTENSION_NAME, SiteExtension.class);
    extension.getSourceDirectory().convention(project.getLayout().getProjectDirectory());
    extension.getTargetDirectoryName().convention(SiteLayout.DEFAULT_TARGET_DIRECTORY_NAME);
    extension.getTreatErrorsAsWarnings().convention(false);
    extension.getLogLevel().convention(SiteLayout.DEFAULT_LOG_LEVEL);
    extension.getIncludeDrafts().convention(false);
    extension.getProduction().convention(
      project.getProviders().environmentVariable("SITE_PUBLISHER_PRODUCTION")
        .map(value -> value.equalsIgnoreCase("true"))
        .orElse(false)
    );
    extension.getPrettyPrintWidth().convention(SiteLayout.DEFAULT_PRETTY_PRINT_WIDTH);
    extension.getPrettyPrintSentencePerLine().convention(SiteLayout.DEFAULT_SENTENCE_PER_LINE);

    Configuration classpath = project.getConfigurations().create(CONFIGURATION_NAME, configuration -> {
      configuration.setDescription(
        "Classpath for generateSite / serveSite / prettyPrintSite (org.podval.tools.publisher). Not the compile classpath."
      );
      configuration.setCanBeConsumed(false);
      configuration.setCanBeResolved(true);
      configuration.defaultDependencies(dependencies ->
        dependencies.add(project.getDependencies().create(PUBLISHER_COORDINATE))
      );
    });

    JavaToolchainService toolchains = project.getExtensions().getByType(JavaToolchainService.class);
    Provider<JavaLauncher> java25 = toolchains.launcherFor(spec ->
      spec.getLanguageVersion().set(JavaLanguageVersion.of(SiteLayout.JAVA_LANGUAGE_VERSION))
    );

    registerSiteExec(project, extension, classpath, java25, GENERATE_TASK,
      "Generate the static site into the target directory", false, false);
    registerSiteExec(project, extension, classpath, java25, SERVE_TASK,
      "Generate the static site and serve it locally", true, false);
    registerSiteExec(project, extension, classpath, java25, PRETTY_PRINT_TASK,
      "Pretty-print authored TEI, DocBook, Markdown, and AsciiDoc sources in place", false, true);
    attachCheck(project);
  }

  // Registering check inside apply collides when the Java plugin is applied later in the same build.
  private static void attachCheck(Project project) {
    project.getTasks().configureEach(task -> {
      if (!LifecycleBasePlugin.CHECK_TASK_NAME.equals(task.getName())) {
        return;
      }
      task.dependsOn(project.getTasks().named(GENERATE_TASK));
    });
    project.afterEvaluate(evaluated -> {
      if (evaluated.getTasks().findByName(LifecycleBasePlugin.CHECK_TASK_NAME) != null) {
        return;
      }
      evaluated.getTasks().register(LifecycleBasePlugin.CHECK_TASK_NAME, task -> {
        task.setGroup(LifecycleBasePlugin.VERIFICATION_GROUP);
        task.setDescription("Runs all checks.");
        task.dependsOn(evaluated.getTasks().named(GENERATE_TASK));
      });
    });
  }

  private static void registerSiteExec(
    Project project,
    SiteExtension extension,
    Configuration classpath,
    Provider<JavaLauncher> javaLauncher,
    String taskName,
    String description,
    boolean serve,
    boolean prettyPrint
  ) {
    project.getTasks().register(taskName, JavaExec.class, task -> {
      task.setGroup("documentation");
      task.setDescription(description);
      task.getMainClass().set(MAIN_CLASS);
      task.classpath(classpath);
      task.getJavaLauncher().set(javaLauncher);
      task.jvmArgs(SiteLayout.JDK_COMPAT_JVM_ARGS);
      task.environment(SiteLayout.PLAYWRIGHT_SKIP_VALIDATE_HOST_REQUIREMENTS, "1");
      task.environment(
        SiteLayout.PLAYWRIGHT_BROWSERS_PATH,
        SiteLayout.playwrightBrowsersPath(project.getGradle().getGradleUserHomeDir())
      );

      SiteArgsProvider args = project.getObjects().newInstance(SiteArgsProvider.class);
      args.getSourcePath().set(extension.getSourceDirectory().map(dir -> dir.getAsFile().getAbsolutePath()));
      args.getTargetDirectoryName().set(extension.getTargetDirectoryName());
      args.getTreatErrorsAsWarnings().set(extension.getTreatErrorsAsWarnings());
      args.getLogLevel().set(extension.getLogLevel());
      args.getIncludeDrafts().set(extension.getIncludeDrafts());
      args.getProduction().set(extension.getProduction());
      args.getServe().set(serve);
      args.getPrettyPrint().set(prettyPrint);
      args.getEmitProseFlags().set(prettyPrint);
      args.getWidth().set(extension.getPrettyPrintWidth());
      args.getSentencePerLine().set(extension.getPrettyPrintSentencePerLine());
      task.getArgumentProviders().add(args);

      DirectoryProperty sourceDirectory = extension.getSourceDirectory();
      Provider<String> targetDirectoryName = extension.getTargetDirectoryName();
      Provider<File> targetDirectory = project.provider(() ->
        SiteLayout.resolveTarget(sourceDirectory.get().getAsFile(), targetDirectoryName.get())
      );

      task.getInputs().files(project.provider(() ->
        sourceTree(project, sourceDirectory.get().getAsFile(), targetDirectory.get())
      )).withPropertyName("siteSources")
        .withPathSensitivity(PathSensitivity.RELATIVE)
        .ignoreEmptyDirectories();

      if (!prettyPrint) {
        task.getInputs().files(project.provider(() ->
          gitHeadInputs(sourceDirectory.get().getAsFile())
        )).withPropertyName("gitHead")
          .withPathSensitivity(PathSensitivity.NONE)
          .optional();
      }

      // Pretty-print rewrites sources. It does not publish the target directory.
      if (prettyPrint) {
        task.getOutputs().upToDateWhen(ignored -> false);
        task.getOutputs().cacheIf(ignored -> false);
      } else {
        task.getOutputs().dir(project.getLayout().dir(targetDirectory)).withPropertyName("siteTarget");
        // The generator rewrites the tree when it runs; up-to-date can skip the run. Do not cache.
        task.getOutputs().cacheIf(ignored -> false);
        if (serve) {
          task.getOutputs().upToDateWhen(ignored -> false);
        }
      }
    });
  }

  /** HEAD, the resolved ref, and packed-refs. Empty when the source is not in a Git work tree. */
  static List<File> gitHeadInputs(File sourceDirectory) {
    File gitDir = findGitDir(sourceDirectory);
    if (gitDir == null) {
      return List.of();
    }
    List<File> inputs = new ArrayList<>();
    File head = new File(gitDir, "HEAD");
    if (head.isFile()) {
      inputs.add(head);
      String text = readHead(head);
      if (text.startsWith("ref:")) {
        File ref = new File(gitDir, text.substring(4).trim());
        if (ref.isFile()) {
          inputs.add(ref);
        }
      }
    }
    File packed = new File(gitDir, "packed-refs");
    if (packed.isFile()) {
      inputs.add(packed);
    }
    File common = commonDir(gitDir);
    if (common != null && !common.equals(gitDir)) {
      File commonPacked = new File(common, "packed-refs");
      if (commonPacked.isFile()) {
        inputs.add(commonPacked);
      }
      if (head.isFile()) {
        String text = readHead(head);
        if (text.startsWith("ref:")) {
          File ref = new File(common, text.substring(4).trim());
          if (ref.isFile() && !inputs.contains(ref)) {
            inputs.add(ref);
          }
        }
      }
    }
    return inputs;
  }

  static File findGitDir(File start) {
    File dir = start.getAbsoluteFile();
    while (dir != null) {
      File dotGit = new File(dir, ".git");
      if (dotGit.isDirectory()) {
        return dotGit;
      }
      if (dotGit.isFile()) {
        File resolved = resolveGitFile(dotGit);
        if (resolved != null) {
          return resolved;
        }
      }
      dir = dir.getParentFile();
    }
    return null;
  }

  private static File resolveGitFile(File dotGit) {
    try {
      String text = Files.readString(dotGit.toPath(), StandardCharsets.UTF_8).trim();
      if (!text.startsWith("gitdir:")) {
        return null;
      }
      File gitDir = new File(text.substring("gitdir:".length()).trim());
      if (!gitDir.isAbsolute()) {
        gitDir = new File(dotGit.getParentFile(), gitDir.getPath());
      }
      return gitDir.isDirectory() ? gitDir.getAbsoluteFile() : null;
    } catch (IOException ignored) {
      return null;
    }
  }

  private static File commonDir(File gitDir) {
    File common = new File(gitDir, "commondir");
    if (!common.isFile()) {
      return gitDir;
    }
    try {
      String text = Files.readString(common.toPath(), StandardCharsets.UTF_8).trim();
      File resolved = new File(text);
      if (!resolved.isAbsolute()) {
        resolved = new File(gitDir, text);
      }
      return resolved.getAbsoluteFile();
    } catch (IOException ignored) {
      return gitDir;
    }
  }

  private static String readHead(File head) {
    try {
      return Files.readString(head.toPath(), StandardCharsets.UTF_8).trim();
    } catch (IOException ignored) {
      return "";
    }
  }

  static ConfigurableFileTree sourceTree(Project project, File sourceDirectory, File targetDirectory) {
    ConfigurableFileTree tree = project.fileTree(sourceDirectory);
    tree.exclude("build/**");
    tree.exclude(".gradle/**");
    for (String pattern : targetExcludes(sourceDirectory, targetDirectory)) {
      tree.exclude(pattern);
    }
    return tree;
  }

  /** Target and its sidecars, when `relativize` says they sit under the source. Not task outputs. */
  static List<String> targetExcludes(File sourceDirectory, File targetDirectory) {
    List<File> directories = new ArrayList<>();
    directories.add(targetDirectory);
    File parent = targetDirectory.getParentFile();
    if (parent != null) {
      String targetName = targetDirectory.getName();
      directories.add(new File(parent, SiteLayout.stagingDirectoryName(targetName)));
      directories.add(new File(parent, SiteLayout.previousDirectoryName(targetName)));
    }
    List<String> excludes = new ArrayList<>();
    for (File directory : directories) {
      String relative = relativize(sourceDirectory.getAbsoluteFile(), directory);
      if (relative != null) {
        excludes.add(relative);
        excludes.add(relative + "/**");
      }
    }
    return excludes;
  }

  /** Relative path of {@code child} under {@code parent}, or {@code null} if it is not a descendant. */
  static String relativize(File parent, File child) {
    Path parentPath = parent.toPath().toAbsolutePath().normalize();
    Path childPath = child.toPath().toAbsolutePath().normalize();
    if (!childPath.startsWith(parentPath)) return null;
    String relative = parentPath.relativize(childPath).toString().replace('\\', '/');
    return relative.isEmpty() ? null : relative;
  }
}
