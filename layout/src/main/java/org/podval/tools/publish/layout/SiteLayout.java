package org.podval.tools.publish.layout;

import java.io.File;
import java.util.List;

public final class SiteLayout {
  private SiteLayout() {}

  public static final String DEFAULT_TARGET_DIRECTORY_NAME = "_site";
  public static final int DEFAULT_PRETTY_PRINT_WIDTH = 120;
  public static final boolean DEFAULT_SENTENCE_PER_LINE = true;
  public static final String DEFAULT_LOG_LEVEL = "INFO";
  public static final int JAVA_LANGUAGE_VERSION = 25;

  public static final String NATIVE_ACCESS = "--enable-native-access=ALL-UNNAMED";
  public static final String UNSAFE_ACCESS = "--sun-misc-unsafe-memory-access=allow";
  public static final List<String> JDK_COMPAT_JVM_ARGS = List.of(NATIVE_ACCESS, UNSAFE_ACCESS);

  public static final String PLAYWRIGHT_SKIP_VALIDATE_HOST_REQUIREMENTS =
    "PLAYWRIGHT_SKIP_VALIDATE_HOST_REQUIREMENTS";
  public static final String PLAYWRIGHT_BROWSERS_PATH = "PLAYWRIGHT_BROWSERS_PATH";

  public static String playwrightBrowsersPath(File gradleUserHome) {
    return new File(gradleUserHome, "ms-playwright").getAbsolutePath();
  }

  public static String defaultPlaywrightBrowsersPath() {
    return new File(new File(System.getProperty("user.home")), ".gradle/ms-playwright").getAbsolutePath();
  }

  public static String stagingDirectoryName(String targetName) {
    return "." + targetName + ".site-publisher-staging";
  }

  public static String previousDirectoryName(String targetName) {
    return "." + targetName + ".site-publisher-previous";
  }

  // Absolute `--target-directory-name` is used as-is: `File(parent, child)` on Unix
  // would otherwise treat `/abs` as a path under the source tree.
  public static File resolveTarget(File sourceDirectory, String targetDirectoryName) {
    File named = new File(targetDirectoryName);
    File target = named.isAbsolute() ? named : new File(sourceDirectory, targetDirectoryName);
    return target.getAbsoluteFile();
  }
}
