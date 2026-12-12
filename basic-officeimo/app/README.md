Constructing a narrowly scoped application from empirically established runtime requirements, rather than accepting the vendor's entire package dependency graph as the application's runtime specification

### Narrowly Scoped Application Construction and Runtime Dependency Control

The project constructs a narrowly scoped application and deploys it using a custom, multi-stage Docker build.

Rather than relying exclusively on vendor NuGet package metadata and its transitive dependency graph to determine the final runtime footprint, the build process examines the compiler's stock `csc` invocation and its `/reference:` set, then independently establishes the minimum set of assemblies required by the application's actual functionality.

This includes removing unrelated assemblies (such as `OfficeIMO.EPUB.Markdown.dll` and similar modules), eliminating unnecessary framework references (such as `Windows.Registry.dll`), and validating the resulting assembly set through empirical build and runtime testing.

The resulting deployment reduces compiler references from more than 256 to just 16, with further reduction potentially possible.

The custom runtime image is reduced from approximately 250 MB to less than 90 MB, compared with multi-gigabyte general-purpose Docker Wine/Alpine or Debian-based environments.

The outcome is a deliberately constrained application runtime, with dependencies selected on demonstrated necessity rather than inherited package metadata alone.
