//! The bindings of an `import` statement.
//!
//! An import tree is a shorthand for a list of plain imports:
//! `import a::{b, c::{d as e, self}};` binds `b` to `a::b`, `e` to `a::c::d`,
//! and `c` to `a::c`. [`import_bindings`] gives that list.

use crate::kind::{ResolvedNode, ResolvedToken, SyntaxKind::*};

/// One binding of an `import` statement.
#[derive(Clone, Debug)]
pub struct ImportBinding<'a> {
    /// The token whose text is the bound name: the identifier after `as`, or
    /// the last segment of `path`.
    pub name: &'a ResolvedToken,
    /// The token that the statement writes for this binding: `name`, or the
    /// `self` that stands for it.
    pub site: &'a ResolvedToken,
    /// The segments of the target path, with the group prefixes in front.
    pub path: Vec<&'a ResolvedToken>,
}

/// The bindings of an `ImportStmt` node, in source order.
pub fn import_bindings(stmt: &ResolvedNode) -> Vec<ImportBinding<'_>> {
    let mut bindings = Vec::new();
    if let Some(tree) = stmt.children().find(|n| n.kind() == ImportTree) {
        import_bindings_impl(tree, &mut Vec::new(), &mut bindings);
    }
    bindings
}

fn import_bindings_impl<'a>(
    tree: &'a ResolvedNode,
    prefix: &mut Vec<&'a ResolvedToken>,
    bindings: &mut Vec<ImportBinding<'a>>,
) {
    let depth = prefix.len();
    let written: Vec<&ResolvedToken> = tree
        .children()
        .filter(|n| n.kind() == Path)
        .flat_map(direct_tokens)
        .filter(|t| t.kind().is_ident_like())
        .collect();
    let Some(&last) = written.last() else {
        return;
    };
    match tree.children().find(|n| n.kind() == ImportGroup) {
        Some(group) => {
            prefix.extend(written);
            for subtree in group.children().filter(|n| n.kind() == ImportTree) {
                import_bindings_impl(subtree, prefix, bindings);
            }
        }
        None => {
            // In a group, `self` names the path that the group follows.
            let names_prefix = depth > 0 && written.len() == 1 && last.text() == "self";
            if !names_prefix {
                prefix.extend(written);
            }
            let rename = direct_tokens(tree)
                .skip_while(|t| t.kind() != AsKw)
                .skip(1) // the `as` token itself is identifier-like
                .find(|t| t.kind().is_ident_like());
            bindings.push(ImportBinding {
                name: rename.unwrap_or(prefix[prefix.len() - 1]),
                site: rename.unwrap_or(last),
                path: prefix.clone(),
            });
        }
    }
    prefix.truncate(depth);
}

fn direct_tokens(node: &ResolvedNode) -> impl Iterator<Item = &ResolvedToken> {
    node.children_with_tokens()
        .filter_map(|el| el.as_token().copied())
        .filter(|t| !t.kind().is_trivia())
}
