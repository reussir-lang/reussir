//! Dependency resolution over the local path graph.
//!
//! Dependencies come from local paths or the shipped std bundle. Each exists in
//! exactly one version — its manifest's `package.version`. Resolution is
//! therefore a **feasibility check**, not solution finding: load the
//! transitive graph, hand pubgrub a universe with one version per package,
//! and let it verify every constraint is satisfiable together (or explain
//! the conflict). Running the real solver now, instead of a hand-rolled
//! constraint loop, is deliberate — it pins the manifest schema and the
//! error-reporting surface to what a future registry (many candidate
//! versions per package) will need, with only the provider changing.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use pubgrub::{
    DefaultStringReporter, OfflineDependencyProvider, PubGrubError, Ranges, Reporter,
    SemanticVersion,
};

use crate::Error;
use crate::manifest::{self, Loaded};

/// One package of the loaded graph.
#[derive(Debug, Clone)]
pub struct Node {
    /// The manifest directory (canonical), the package's identity on disk.
    pub dir: PathBuf,
    /// The declared `package.version` (defaulted to `0.0.0`).
    pub version: SemanticVersion,
    /// The evaluated manifest.
    pub loaded: Loaded,
    /// Dependency names, in name order (the manifest map is sorted).
    pub dependencies: Vec<String>,
    /// Selected cache artifacts and their lease, retained for this build.
    pub(crate) artifacts: std::cell::OnceCell<crate::plan::Artifacts>,
    /// The digest of the artifacts. Only a dependent asks for it, and thus the
    /// artifacts are complete.
    pub(crate) digest: std::cell::OnceCell<String>,
}

/// The transitive path-dependency graph, keyed by package name. One
/// namespace: two directories claiming one name is an error, as is a
/// dependency key that differs from the package's own declared name.
#[derive(Debug, Clone)]
pub struct Graph {
    /// The root package's name.
    pub root: String,
    pub nodes: BTreeMap<String, Node>,
}

/// The checked outcome: every package pinned to its (single) version, in
/// name order.
#[derive(Debug)]
pub struct Solution {
    pub pinned: BTreeMap<String, SemanticVersion>,
}

/// The bundled libraries, whose names are reserved: `rrc --builtin` lifts the
/// reservation for their own builds and elaborates them with every feature.
pub(crate) const BUILTIN_PACKAGES: &[&str] = &["core", "std"];

/// Load the transitive graph rooted at `root`'s manifest.
pub fn load_graph(root: &Loaded) -> Result<Graph, Error> {
    load_graph_with(root, None)
}

/// [`load_graph`], with the bundled `core` package (at `core_dir`) grafted
/// in: loaded like any other node and made an implicit dependency of every
/// package that does not set `package.no_core`. Its edge carries no
/// manifest entry, so constraint lookups fall back to `*`.
pub fn load_graph_with(root: &Loaded, core_dir: Option<&Path>) -> Result<Graph, Error> {
    load_graph_impl(root, core_dir, None)
}

/// Load shipped libraries on demand. std enters the graph only when a package
/// explicitly declares a pathless `std` dependency; explicit paths win.
pub fn load_graph_bundled(root: &Loaded, build_dir: &Path) -> Result<Graph, Error> {
    let core_dir = crate::bundled::CORE.unpack(build_dir)?;
    load_graph_impl(root, Some(&core_dir), Some(build_dir))
}

fn load_graph_impl(
    root: &Loaded,
    core_dir: Option<&Path>,
    build_dir: Option<&Path>,
) -> Result<Graph, Error> {
    let mut nodes: BTreeMap<String, Node> = BTreeMap::new();
    let root_name = root.manifest.package.name.clone();
    let mut queue: Vec<(String, Loaded)> = vec![(root_name.clone(), root.clone())];
    while let Some((name, loaded)) = queue.pop() {
        let dir = manifest_dir(&loaded)?;
        if let Some(existing) = nodes.get(&name) {
            if existing.dir != dir {
                return Err(Error::ConflictingPackages {
                    name: name.clone(),
                    first: existing.dir.clone(),
                    second: dir,
                });
            }
            continue;
        }
        let mut dependencies = Vec::new();
        for (dep_name, dep) in &loaded.manifest.dependencies {
            let dep_dir = match &dep.path {
                Some(path) => dir.join(path),
                None if dep_name == "std" => {
                    crate::bundled::STD.unpack(build_dir.ok_or(Error::MissingBundleDirectory)?)?
                }
                None => {
                    return Err(Error::MissingDependencyPath {
                        dependency: dep_name.clone(),
                    });
                }
            };
            let dep_manifest = dep_dir.join(manifest::MANIFEST_FILE);
            let dep_loaded =
                manifest::load(&dep_manifest).map_err(|source| Error::DependencyManifest {
                    dependency: dep_name.clone(),
                    package: name.clone(),
                    path: dep_manifest.clone(),
                    source,
                })?;
            // The key is the name everything references the package by;
            // renaming would silently fork one package into two identities.
            if dep_loaded.manifest.package.name != *dep_name {
                return Err(Error::DependencyName {
                    dependency: dep_name.clone(),
                    package: name.clone(),
                    declared: dep_loaded.manifest.package.name.clone(),
                    path: dep_manifest,
                });
            }
            dependencies.push(dep_name.clone());
            queue.push((dep_name.clone(), dep_loaded));
        }
        let version = declared_version(&loaded)?;
        nodes.insert(
            name,
            Node {
                dir,
                version,
                loaded,
                dependencies,
                artifacts: Default::default(),
                digest: Default::default(),
            },
        );
    }
    if let Some(core_dir) = core_dir
        && !nodes.contains_key("core")
    {
        let manifest = core_dir.join(manifest::MANIFEST_FILE);
        let loaded = manifest::load(&manifest).map_err(Error::CoreManifest)?;
        let version = declared_version(&loaded)?;
        nodes.insert(
            "core".to_owned(),
            Node {
                dir: core_dir.to_path_buf(),
                version,
                loaded,
                dependencies: Vec::new(),
                artifacts: Default::default(),
                digest: Default::default(),
            },
        );
        for (name, node) in nodes.iter_mut() {
            if name != "core"
                && !node.loaded.manifest.package.no_core
                && !node.dependencies.contains(&"core".to_owned())
            {
                node.dependencies.push("core".to_owned());
            }
        }
    }
    Ok(Graph {
        root: root_name,
        nodes,
    })
}

/// Run the pubgrub feasibility check over the loaded graph.
pub fn check(graph: &Graph) -> Result<Solution, Error> {
    let mut provider = OfflineDependencyProvider::<String, Ranges<SemanticVersion>>::new();
    for (name, node) in &graph.nodes {
        let deps: Vec<(String, Ranges<SemanticVersion>)> = node
            .dependencies
            .iter()
            .map(|dep_name| {
                // An implicit `core` edge has no manifest entry: any version.
                let constraint = node
                    .loaded
                    .manifest
                    .dependencies
                    .get(dep_name)
                    .and_then(|d| d.version.as_deref());
                Ok((dep_name.clone(), parse_constraint(constraint)?))
            })
            .collect::<Result<_, Error>>()?;
        provider.add_dependencies(name.clone(), node.version, deps);
    }
    let root = &graph.nodes[&graph.root];
    let solution =
        pubgrub::resolve(&provider, graph.root.clone(), root.version).map_err(|mut source| {
            let diagnostic = match &mut source {
                PubGrubError::NoSolution(tree) => {
                    tree.collapse_no_versions();
                    DefaultStringReporter::report(tree)
                }
                other => other.to_string(),
            };
            Error::Resolution {
                diagnostic,
                source: Box::new(source),
            }
        })?;
    Ok(Solution {
        pinned: solution.into_iter().collect(),
    })
}

/// The manifest's directory, canonicalized — the identity that detects one
/// package reached through two different relative spellings.
fn manifest_dir(loaded: &Loaded) -> Result<PathBuf, Error> {
    let dir = loaded
        .path
        .parent()
        .filter(|d| !d.as_os_str().is_empty())
        .unwrap_or(Path::new("."));
    dir.canonicalize()
        .map_err(|source| Error::file("canonicalize", dir, source))
}

/// The package's declared version, `0.0.0` when absent.
fn declared_version(loaded: &Loaded) -> Result<SemanticVersion, Error> {
    match &loaded.manifest.package.version {
        None => Ok(SemanticVersion::zero()),
        Some(text) => text.parse().map_err(|source| Error::PackageVersion {
            package: loaded.manifest.package.name.clone(),
            version: text.clone(),
            source,
        }),
    }
}

/// Parse a manifest constraint into a version range: `*`/absent (any),
/// `1.2.3` (exact), `^x[.y[.z]]` (compatible: up to the next breaking
/// version, semver's caret rule), `1.2` / `1` (prefix).
fn parse_constraint(text: Option<&str>) -> Result<Ranges<SemanticVersion>, Error> {
    let Some(text) = text else {
        return Ok(Ranges::full());
    };
    let text = text.trim();
    if text == "*" {
        return Ok(Ranges::full());
    }
    let parse = |t: &str| -> Result<SemanticVersion, Error> {
        t.parse().map_err(|source| Error::VersionConstraint {
            constraint: text.to_owned(),
            source,
        })
    };
    if let Some(rest) = text.strip_prefix('^') {
        let (low, given) = parse_prefix(rest, &parse)?;
        return Ok(Ranges::between(low, bump_breaking(low, given)));
    }
    let (low, given) = parse_prefix(text, &parse)?;
    match given {
        3 => Ok(Ranges::singleton(low)),
        2 => Ok(Ranges::between(low, low.bump_minor())),
        _ => Ok(Ranges::between(low, low.bump_major())),
    }
}

/// Parse a possibly-partial version (`1`, `1.2`, `1.2.3`), zero-padded, and
/// how many components were given.
fn parse_prefix(
    text: &str,
    parse: &impl Fn(&str) -> Result<SemanticVersion, Error>,
) -> Result<(SemanticVersion, usize), Error> {
    let given = text.split('.').count();
    let padded = match given {
        3 => text.to_owned(),
        2 => format!("{text}.0"),
        1 => format!("{text}.0.0"),
        _ => {
            return Err(Error::InvalidConstraintShape {
                constraint: text.to_owned(),
            });
        }
    };
    Ok((parse(&padded)?, given))
}

/// The smallest version `^low` excludes: the next breaking one under
/// semver's caret rule, honoring how many components were written
/// (`^1.2.3` < 2.0.0, `^0.2` < 0.3.0, `^0.0.3` < 0.0.4, `^0` < 1.0.0,
/// `^0.0` < 0.1.0).
fn bump_breaking(low: SemanticVersion, given: usize) -> SemanticVersion {
    let (major, minor, _patch): (u32, u32, u32) = low.into();
    match (major, minor, given) {
        (0, 0, 3) => low.bump_patch(),
        (0, 0, 2) => low.bump_minor(),
        (0, 0, _) => low.bump_major(),
        (0, _, _) => low.bump_minor(),
        _ => low.bump_major(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn write_pkg(
        dir: &Path,
        name: &str,
        version: Option<&str>,
        deps: &[(&str, &str, Option<&str>)],
    ) {
        std::fs::create_dir_all(dir).unwrap();
        let version = version.map_or(String::new(), |v| format!("version = \"{v}\","));
        let deps = deps
            .iter()
            .map(|(dep, path, constraint)| {
                let constraint =
                    constraint.map_or(String::new(), |c| format!(", version = \"{c}\""));
                format!("dependencies.{dep} = {{ path = \"{path}\"{constraint} }},")
            })
            .collect::<Vec<_>>()
            .join("\n");
        std::fs::write(
            dir.join(manifest::MANIFEST_FILE),
            format!("{{ package = {{ name = \"{name}\", {version} }}, {deps} }}"),
        )
        .unwrap();
    }

    fn graph_of(root: &Path) -> Result<Graph, Error> {
        let loaded = manifest::load(&root.join(manifest::MANIFEST_FILE)).unwrap();
        load_graph(&loaded)
    }

    /// The transitive graph loads, and the feasibility check pins every
    /// package at its declared version.
    #[test]
    fn a_satisfiable_graph_solves_to_the_declared_versions() {
        let tmp = tempfile::tempdir().unwrap();
        write_pkg(
            &tmp.path().join("app"),
            "app",
            Some("0.1.0"),
            &[("util", "../util", Some("^1.2")), ("logs", "../logs", None)],
        );
        write_pkg(
            &tmp.path().join("util"),
            "util",
            Some("1.2.9"),
            &[("logs", "../logs", Some("0.3"))],
        );
        write_pkg(&tmp.path().join("logs"), "logs", Some("0.3.4"), &[]);

        let graph = graph_of(&tmp.path().join("app")).unwrap();
        assert_eq!(graph.root, "app");
        assert_eq!(graph.nodes.len(), 3);
        let solution = check(&graph).unwrap();
        assert_eq!(solution.pinned["app"].to_string(), "0.1.0");
        assert_eq!(solution.pinned["util"].to_string(), "1.2.9");
        assert_eq!(solution.pinned["logs"].to_string(), "0.3.4");
    }

    /// An unsatisfiable constraint fails with pubgrub's derivation, naming
    /// the packages involved.
    #[test]
    fn an_unsatisfiable_constraint_reports_the_conflict() {
        let tmp = tempfile::tempdir().unwrap();
        write_pkg(
            &tmp.path().join("app"),
            "app",
            Some("0.1.0"),
            &[("util", "../util", Some("^2.0.0"))],
        );
        write_pkg(&tmp.path().join("util"), "util", Some("1.2.9"), &[]);

        let err = check(&graph_of(&tmp.path().join("app")).unwrap()).unwrap_err();
        assert!(
            err.to_string().contains("dependency resolution failed"),
            "{err}"
        );
        assert!(err.to_string().contains("util"), "{err}");
    }

    /// A shared dependency reached through two spellings is one node; a key
    /// that contradicts the package's declared name is refused.
    #[test]
    fn identities_are_by_name_and_directory() {
        let tmp = tempfile::tempdir().unwrap();
        write_pkg(
            &tmp.path().join("app"),
            "app",
            None,
            &[("mislabeled", "../util", None)],
        );
        write_pkg(&tmp.path().join("util"), "util", Some("1.0.0"), &[]);
        let err = graph_of(&tmp.path().join("app")).unwrap_err();
        assert!(
            err.to_string()
                .contains("the key and the package name must agree"),
            "{err}"
        );
    }

    /// The constraint grammar, at its edges.
    #[test]
    fn constraints_parse_to_semver_ranges() {
        let v = |t: &str| t.parse::<SemanticVersion>().unwrap();
        let within = |c: Option<&str>, t: &str| parse_constraint(c).unwrap().contains(&v(t));
        assert!(within(None, "9.9.9"));
        assert!(within(Some("*"), "0.0.1"));
        assert!(within(Some("1.2.3"), "1.2.3") && !within(Some("1.2.3"), "1.2.4"));
        assert!(within(Some("^1.2.3"), "1.9.0") && !within(Some("^1.2.3"), "2.0.0"));
        assert!(within(Some("^0.2.3"), "0.2.9") && !within(Some("^0.2.3"), "0.3.0"));
        assert!(within(Some("^0.0.3"), "0.0.3") && !within(Some("^0.0.3"), "0.0.4"));
        assert!(within(Some("1.2"), "1.2.7") && !within(Some("1.2"), "1.3.0"));
        assert!(within(Some("1"), "1.9.9") && !within(Some("1"), "2.0.0"));
        assert!(within(Some("^1.2"), "1.9.0") && !within(Some("^1.2"), "2.0.0"));
        assert!(!within(Some("^1.2"), "1.1.9"));
        assert!(within(Some("^0"), "0.9.9") && !within(Some("^0"), "1.0.0"));
        assert!(within(Some("^0.0"), "0.0.9") && !within(Some("^0.0"), "0.1.0"));
        assert!(parse_constraint(Some("nope")).is_err());
        assert!(parse_constraint(Some("1.2.3.4")).is_err());
    }
    #[test]
    fn bundled_std_is_opt_in_and_checked_by_the_solver() {
        let tmp = tempfile::tempdir().unwrap();
        let path = tmp.path().join("rene.ncl");
        let build = tmp.path().join("build");
        std::fs::write(&path, r#"{ package.name = "app" }"#).unwrap();
        let root = manifest::load(&path).unwrap();
        let graph = load_graph_bundled(&root, &build).unwrap();
        assert!(!graph.nodes.contains_key("std"));
        assert!(!build.join("std-src").exists());
        std::fs::write(
            &path,
            r#"{ package.name = "app", dependencies.std.version = "^0.1" }"#,
        )
        .unwrap();
        let graph = load_graph_bundled(&manifest::load(&path).unwrap(), &build).unwrap();
        assert!(graph.nodes["app"].dependencies.contains(&"std".into()));
        assert!(graph.nodes["std"].dependencies.contains(&"core".into()));
        assert_eq!(
            graph.nodes["std"].dir,
            crate::bundled::STD.dir(&build).canonicalize().unwrap()
        );
        assert!(check(&graph).is_ok());
        std::fs::write(
            &path,
            r#"{ package.name = "app", dependencies.std.version = "^9" }"#,
        )
        .unwrap();
        let graph = load_graph_bundled(&manifest::load(&path).unwrap(), &build).unwrap();
        assert!(check(&graph).unwrap_err().to_string().contains("std"));
    }

    #[test]
    fn local_std_paths_win_and_transitive_bundled_requests_resolve() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path().join("app");
        let local = tmp.path().join("local-std");
        let build = tmp.path().join("build");
        write_pkg(&root, "app", None, &[("std", "../local-std", None)]);
        write_pkg(&local, "std", Some("0.1.0"), &[]);
        let graph =
            load_graph_bundled(&manifest::load(&root.join("rene.ncl")).unwrap(), &build).unwrap();
        assert_eq!(graph.nodes["std"].dir, local.canonicalize().unwrap());
        assert!(!build.join("std-src").exists());
        let util = tmp.path().join("util");
        write_pkg(&root, "app", None, &[("util", "../util", None)]);
        std::fs::create_dir_all(&util).unwrap();
        std::fs::write(
            util.join("rene.ncl"),
            r#"{ package.name = "util", dependencies.std = {} }"#,
        )
        .unwrap();
        let graph =
            load_graph_bundled(&manifest::load(&root.join("rene.ncl")).unwrap(), &build).unwrap();
        assert!(graph.nodes["util"].dependencies.contains(&"std".into()));
        assert!(check(&graph).is_ok());
    }
}
