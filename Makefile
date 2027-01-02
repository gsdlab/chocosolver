# the build date that clafersg --version prints: the day of SOURCE_DATE_EPOCH if it is set,
# e.g. to the release date, otherwise the day of the build (solver/pom.xml)
BUILD_DATE := $(if $(SOURCE_DATE_EPOCH),-Dbuild.date=$(shell date -u -d @$(SOURCE_DATE_EPOCH) +%F))

all:
	mvn install $(BUILD_DATE)

javadoc:
	mvn package javadoc:aggregate -DskipTests -Dlinksource=true \
		-DexcludePackageNames=org.alloytools.*:org.chocosolver.*
	@echo "Developer reminder: Copy the contents of target/reports/apidocs to the gh-pages branch to update the online Javadocs."

jacoco:
	mvn org.jacoco:jacoco-maven-plugin:prepare-agent test org.jacoco:jacoco-maven-plugin:report
	@echo "Developer note: firefox target/site/jacoco/index.html"

clean:
	mvn clean

install:
	mkdir -p "$(to)" "$(to)/docs" "$(to)/lsp" "$(to)/frontend"
	cp -f README.md "$(to)/clafersg-README.md"
	cp -f MIGRATING_TO_JAVA.md "$(to)/MIGRATING_TO_JAVA.md"
	cp -f docs/*.md "$(to)/docs/"
	rm -f "$(to)/z3/README.md"
	cp -f lsp/README.md "$(to)/lsp/README.md"
	cp -f frontend/CLI_COMPATIBILITY.md frontend/INDEXED_SEQUENCES.md frontend/TEMPORAL_SEMANTICS.md "$(to)/frontend/"
	cp -f solver/target/clafersg-0.7.0-jar-with-dependencies.jar "$(to)/clafersg.jar"
	cp -f solver/clafersg "$(to)/clafersg"
	cp -f lsp/target/clafer-language-server-0.7.0-jar-with-dependencies.jar "$(to)/clafer-ls.jar"
	cp -f lsp/clafer-ls "$(to)/clafer-ls"
	cp -f frontend/target/clafer-frontend-0.7.0-jar-with-dependencies.jar "$(to)/claferc.jar"
	cp -f frontend/claferc "$(to)/claferc"

snapshotInstall:
	mkdir -p "$(to)" "$(to)/docs"
	cp -f README.md "$(to)/clafersg-README.md"
	cp -f docs/*.md "$(to)/docs/"
	rm -f "$(to)/z3/README.md"
	cp -f solver/target/clafersg-0.7.0-SNAPSHOT-jar-with-dependencies.jar "$(to)/clafersg.jar"

# Assemble an already-built Maven release; no Haskell compiler is packaged.
.PHONY: release changelog-lint changelog-check changelog
release:
	python3 release/package.py

changelog-lint:
	python3 release/changelog.py lint

changelog-check:
	python3 release/changelog.py check $(if $(BASE),--base $(BASE))

changelog:
	python3 release/changelog.py build $(if $(DATE),--date "$(DATE)") $(if $(VERSION),--version "$(VERSION)")
