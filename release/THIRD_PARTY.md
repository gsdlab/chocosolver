# Bundled components

The Clafer Java tools are distributed under the accompanying `LICENSE`.
Their dependency JAR contents retain the notices supplied by Maven assemblies.
The external tools below remain separate, unmodified JARs; `manifest.json`
records their immutable download locations and checksums.

Choco-solver 6.0.5 brings `dk.brics:automaton:1.13-1` (previously published
under `dk.brics.automaton`). Its BSD-3-Clause notice is included as
`AUTOMATON-LICENSE` in these archives and as
`META-INF/licenses/dk.brics.automaton-LICENSE.txt` in `clafersg.jar`.
The notice is reproduced from `dk/brics/automaton/Automaton.java` in the
[1.13-1 source artifact](https://repo.maven.apache.org/maven2/dk/brics/automaton/1.13-1/automaton-1.13-1-sources.jar);
the binary dependency does not contain a standalone license file.

* Alloy 6.2.0: https://github.com/AlloyTools/org.alloytools.alloy/releases/tag/v6.2.0
  The distribution includes `META-INF/LICENSE.txt`, `META-INF/NOTICE.txt`,
  `about.html`, and solver-specific notices in `LICENSES/` inside the JAR.
* Ecore2Clafer: from the Clafer repository at
  https://github.com/gsdlab/clafer/tree/160d8512936e6fa20afc4f85b53a4f17b891f344
  The repository's license is included as `ECORE-LICENSE`. The converter JAR
  retains its embedded Eclipse EMF JARs, each with its `about.html` notice.

Alloy and Z3 native libraries are loaded from the solver's bundled dependencies;
they are not downloaded at runtime. Graphviz is a separate host dependency for
archives and an OS package in the runtime image. Temurin and OS package notices
remain in the image supplied by their respective distributions.
