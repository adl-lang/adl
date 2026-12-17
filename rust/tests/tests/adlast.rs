//! The runtime's generated sys.adlast types read the json that `adlc ast`
//! writes. data/sys-ast.json is `adlc ast --combined-output` for the
//! standard library itself.

use adl_rust_test::adlrt::sys::adlast::{DeclType, Module, TypeRef};
use std::collections::HashMap;

fn load() -> HashMap<String, Module> {
    let text = include_str!("../data/sys-ast.json");
    serde_json::from_str(text).expect("adlc ast output parses as sys.adlast.Module")
}

#[test]
fn reads_adlc_ast_output() {
    let modules = load();
    let adlast = &modules["sys.adlast"];
    assert_eq!(adlast.name, "sys.adlast");

    let decl = &adlast.decls["TypeExpr"];
    match &decl.r#type {
        DeclType::Struct(s) => {
            let names: Vec<&str> = s.fields.iter().map(|f| f.name.as_str()).collect();
            assert_eq!(names, ["typeRef", "parameters"]);
            match &s.fields[0].type_expr.type_ref {
                TypeRef::Reference(sn) => assert_eq!(sn.name, "TypeRef"),
                _ => panic!("expected a reference"),
            }
        }
        _ => panic!("expected a struct"),
    }
}

#[test]
fn round_trips() {
    let modules = load();
    let text = serde_json::to_string(&modules).unwrap();
    let again: HashMap<String, Module> = serde_json::from_str(&text).unwrap();
    assert!(modules == again);
}
