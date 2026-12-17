// @generated from adl module sys.dynamic

use serde::Deserialize;
use serde::Serialize;
use super::super::sys::adlast::TypeExpr;

/**
 * A serialised value along with  its type
 */
#[derive(Clone,Deserialize,PartialEq,Serialize)]
pub struct Dynamic {
  #[serde(rename="typeExpr")]
  pub type_expr: TypeExpr,

  pub value: serde_json::Value,
}

impl Dynamic {
  pub fn new(type_expr: TypeExpr, value: serde_json::Value) -> Dynamic {
    Dynamic {
      type_expr: type_expr,
      value: value,
    }
  }
}
