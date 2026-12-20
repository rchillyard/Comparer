Publishing Commands for 12 open-source repositories
===================================================

All twelve default branches are `main`. The six that were `master` were renamed
on 2026-11-03.

Before publishing anything, check what actually needs it
-------------------------------------------------------

As of 2026-11-18 **every project below declares a version already on Maven
Central**, so publishing as-is would attempt to republish an existing version.
What each needs first is the post-release bump, and in four cases a backfilled
tag:

| project     | declared | on Central | tag for it | ready to publish? |
|-------------|----------|------------|------------|-------------------|
| Flog        | 1.1.0    | 1.1.0      | none       | no — bump + tag first |
| Matchers    | 1.1.1    | 1.1.1      | `V1_1_1`   | no — and 0 commits since the tag, so nothing to release |
| Args        | 2.1.0    | 2.1.0      | none       | no — bump + tag first |
| Comparer    | 2.1.0    | 2.1.0      | none       | no — bump + tag first |
| LaScala     | 2.2.0    | 2.2.0      | none       | no — bump + tag first |
| TableParser | 2.5.1    | 2.5.1      | `V2.5.1`   | no — has 2 unreleased commits, but needs a bump |
| Visitor     | 1.8.1    | 1.8.0      | `V1.8.0`   | bump is correct; only publish if 1.8.1 is wanted |

Run this to re-check before any release:

```bash
for p in Flog Matchers Args Comparer Visitor LaScala TableParser Gambit Gryphon Majabigwaduce Number XmlDoc; do a=$(echo "$p" | tr 'A-Z' 'a-z'); v=$(grep -hoE '^ *(ThisBuild / )?version *:= *"[^"]+"' ~/IdeaProjects/$p/build.sbt ~/IdeaProjects/$p/version.sbt 2>/dev/null | head -1 | grep -oE '"[^"]+"' | tr -d '"'); c=$(curl -s "https://repo1.maven.org/maven2/com/phasmidsoftware/${a}_3/maven-metadata.xml" | grep -oE '<latest>[^<]*</latest>' | sed 's/<[^>]*>//g'); printf '%-14s declared %-10s central %s\n' "$p" "${v:-?}" "${c:-?}"; done
```

Publishing one project
----------------------

Not as a single sbt invocation. `clean` must run on its own, and a compile step
between `clean` and the publish avoids a classloader failure seen on
2026-11-17. Both lessons came from real failed releases.

```bash
cd ~/IdeaProjects/PROJECT && git switch -q main && git pull -q --ff-only
```

```bash
grep -nE '^ *(ThisBuild / )?version *:=' build.sbt version.sbt 2>/dev/null
```

```bash
sbt clean
```

```bash
sbt Test/compile
```

```bash
sbt test mimaReportBinaryIssues doc publishSigned sonaUpload
```

Then Publish the deployment in the Central Portal, and tag the merge commit
that was published (see "Release tags" below):

```bash
git tag -a VX.Y.Z -m "Release X.Y.Z" COMMIT && git push origin VX.Y.Z
```

Then create the GitHub release, `sbt doc javaApiDoc makeSite ghpagesPushSite`
(before any version bump: the Javadoc embeds the version), and open a
post-release PR moving `previousRelease` on and `version` to the next patch.

Release tags
------------

**Every release of all twelve is tagged with an annotated tag named `VX.Y.Z`,
with the message `Release X.Y.Z`** (decided 2026-12-20). Annotated rather than
lightweight, because an annotated tag is an object of its own that records who
tagged the release and when; `git describe` considers only annotated tags by
default, and `git push --follow-tags` pushes only those. A lightweight tag is a
bare name for a commit and records nothing about the release.

Before this the twelve were mixed: eight had only lightweight tags, four had
both, and two old naming forms survive (`V1_1_1` in Matchers, `v1.0.x` in
LaScala). **Existing tags are left as they are.** They are published, GitHub
releases point at them, and re-creating one changes what anybody who has
fetched it sees, for no gain. The rule applies from the next release of each
project.

Check a tag with `git cat-file -t VX.Y.Z`: `tag` means annotated, `commit`
means lightweight. To ask whether a tag exists, ask the remote
(`git ls-remote --tags origin`), not the local checkout, which can be missing
one that was pushed or hold one that never was.

Why not a loop
--------------

A loop cannot read the version before publishing, which is the check that
matters most — it is what caught a wrongly-numbered bundle for Gryphon 1.8.0.
It also cannot notice that a bundle validated but was uploaded twice, or decide
whether a given project has anything worth releasing. Each publish wants a
person between the build and the Portal.
