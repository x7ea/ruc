pub mod emit;
pub mod lexer;
pub mod parse;
pub mod typ;
use {
    lexer::{lexer, name::Name},
    parse::SPACE,
};

use derive_more::Unwrap;
use indexmap::{IndexMap, IndexSet};
use ordered_float::OrderedFloat as Float;
use std::{
    fmt::{self, Debug, Display},
    io::{Read, Write, stdin, stdout},
};
use strum::AsRefStr;
use vec1::Vec1;

fn main() {
    macro_rules! ok {
        ($val: expr) => {
            match $val {
                Ok(val) => val.clone(),
                Err(err) => panic!("Error! {err}"),
            }
        };
    }
    let src = {
        let mut buffer = String::new();
        ok!(stdin().read_to_string(&mut buffer));
        buffer.trim().to_owned()
    };
    let asm = ok!(Define::compile(&mut ok!(Define::parse(&src))));
    ok!(stdout().write_all(asm.as_bytes()));
}

// Abstract Syntax Tree (AST)
#[derive(Debug, Clone, PartialEq)]
pub enum Define {
    Function(Signature, (Expr, Type)),
    Declare(Signature, Type),
    Symbol(Name, Type),
    Class(Generic, Object),
}

#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub struct Node {
    id: usize,
    ast: Box<Expr>,
}

#[derive(Debug, Clone, Hash, PartialEq, Eq, AsRefStr)]
pub enum Expr {
    Print(bool, Vec<Node>),
    Block(Vec<Node>),
    // Literal
    Integer(i64),
    Float(Float<f64>),
    Boolean(bool),
    String(String),
    Null(Type),
    // Reference
    Variable(Generic),
    Let(Node, Node),
    Call(Node, Vec<Node>),
    Return(Node),
    // Array
    Array(Vec1<Node>),
    Index(Node, Node),
    Len(Node),
    // Object
    New(Type),
    Enum(Type, Name, Node),
    Member(Node, Name),
    Check(Node),
    // Control
    If(Node, Node, Option<Node>),
    Match(Node, Vec<(Name, Option<Node>, Node)>),
    For(Node, Node, Node),
    While(Node, Node),
    // Operator
    Add(Node, Node),
    Sub(Node, Node),
    Mul(Node, Node),
    Div(Node, Node),
    Mod(Node, Node),
    // Compare
    Eq(Node, Node),
    Ne(Node, Node),
    Gt(Node, Node),
    Lt(Node, Node),
    Ge(Node, Node),
    Le(Node, Node),
    // Logical
    And(Node, Node),
    Or(Node, Node),
    Xor(Node, Node),
    Not(Node),
    // Low-layer IR
    Clone(Node),
    Init(Type, Node),
    Read(Node, Type, Node),
    Write(Node, Node, Node),
}

#[derive(Clone, Default, Eq, Hash, Unwrap, AsRefStr)]
pub enum Type {
    String,
    Integer,
    Boolean,
    Float,
    Array(Box<Type>),
    Class(Generic),
    Function(Lambda),
    #[default]
    Void,
    Any,
}

#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub struct Lambda((Vec<Type>, Box<Type>), Option<Vec<Type>>);

#[derive(Debug, Clone, Hash, Default, PartialEq, Eq)]
pub struct Generic(Name, Vec<Type>);

type Signature = (Generic, IndexMap<Name, Type>);

#[derive(Debug, Clone, PartialEq)]
pub enum Object {
    Struct(IndexMap<Name, Type>),
    Enum(IndexMap<Name, Type>),
}

#[derive(Debug, Default)]
pub struct Context {
    global: Global,
    local: Function,
    table: IndexMap<Name, Function>,
}

#[derive(Debug, Default)]
pub struct Global {
    idx: usize,
    data: String,
    lib: IndexMap<Name, Type>,
    def: IndexMap<Name, Define>,
    table: IndexMap<Name, (Vec<Type>, Object)>,
    alias: IndexMap<Type, Type>,
    extrn: IndexSet<Name>,
    used: IndexSet<Name>,
}

#[derive(Debug, Default, Clone)]
pub struct Function {
    var: IndexMap<Name, Type>,
    scope: IndexMap<Name, Type>,
    typed: IndexMap<usize, Type>,
    expand: IndexMap<usize, Node>,
    used: IndexSet<Name>,
    class: Option<Type>,
    ret: Type,
}
