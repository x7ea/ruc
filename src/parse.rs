use crate::*;

pub static mut INDEX: usize = 0;
pub const SPACE: &str = " ";

impl Define {
    pub fn parse(src: &str) -> Result<Vec<Define>, String> {
        let (src, mut result) = (src.trim().replace("'\n", SPACE), vec![]);
        for line in lexer(&src, "\n")? {
            macro_rules! args {
                ($args: expr) => {{
                    let mut map = IndexMap::new();
                    for arg in lexer($args, ",")? {
                        let (name, typ) = split!(&arg, ":")?;
                        map.insert(Name::new(&name.to_lowercase())?, Type::parse(&typ)?);
                    }
                    map
                }};
            }
            macro_rules! object_declare {
                ($word: literal, $typ: ident) => {
                    if let Some(head) = line.strip_prefix($word) {
                        let (name, layout) = surround!(&head, "{", "}")?;
                        let (name, layout) = (Generic::parse(&name)?, Object::$typ(args!(&layout)));
                        result.push(Define::Class(name, layout));
                    }
                };
            }
            macro_rules! head {
                ($head: expr) => {{
                    let (name, args) = surround!(&$head, "(", ")")?;
                    (Generic::parse(&name)?, args!(&args))
                }};
            }
            macro_rules! body {
                ($body: expr, $typ: expr) => {{ (Expr::Block(vec![Node::parse(&$body)?]), Type::parse(&$typ)?) }};
            }

            if let Some(file) = line.strip_prefix("use ") {
                for file in serial!(file, |x: &str|x.trim().to_owned()) {
                    use std::fs::read_to_string;
                    let Ok(file) = read_to_string(format!("./lib/{file}.rc")) else {
                        return Err(format!("undefined library: {file}"));
                    };
                    result.append(&mut Define::parse(&file)?);
                }
            } else if let Some(ext) = line.strip_prefix("extern fn ") {
                let (head, body) = split!(ext, ":").unwrap_or((ext.to_string(), "()".to_string()));
                if let Ok((name, args)) = surround!(&head, "(", ")") {
                    let head = (Generic::parse(&name)?, args!(&args));
                    result.push(Define::Declare(head, Type::parse(&body)?));
                } else {
                    result.push(Define::Symbol(Name::new(&head)?, Type::parse(&body)?));
                }
            } else if let Some(func) = line.strip_prefix("fn ")
                && let Ok((head, body)) = split!(func, ":")
            {
                let (typ, body) = split!(&body, SPACE)?;
                result.push(Define::Function(head!(head), body!(body, typ)));
            } else if let Some(func) = line.strip_prefix("fn ") {
                let (head, body) = split!(&func, SPACE)?;
                result.push(Define::Function(head!(head), body!(body, "()")));
            }
            object_declare!("struct ", Struct);
            object_declare!("enum ", Enum);
        }  Ok(    result)

    }
}

impl Node {
     fn new(ast: Expr) -> Node {
        unsafe{INDEX += 1;
        Node {
            id: INDEX,
            ast: Box::new(ast),
        }}
    }

    fn parse(src: &str) -> Result<Node, String> {
        let src = src.trim();
        macro_rules! parse {
            ($src: expr) => {{ Node::parse(&$src)? }};
        }
        Ok(Node::new(if let Some(src) = src.strip_prefix("print ") {
           Expr::Print(true, serial!(src, Node::parse))
        } else if let Some(src) = src.strip_prefix("format ") {
           Expr::Print(false, serial!(src, Node::parse))
        } else if let Some(src) = src.strip_prefix("let ") {
            if let Ok((name, val)) = split!(src, "=") {
                returnExpr::Let(parse!(&name), parse!(&val));
            }
            let (name, typ) = split!(src, ":")?;
            let typ = Node::new(Expr::Null(Type::parse(&typ)?));
           Expr::Let(parse!(&name), typ)
        } else if let Some(src) = src.strip_prefix("if ") {
            let (cond, body) = split!(src, "then")?;
            if let Ok((then, els)) = split!(&body, "else") {
               Expr::If(parse!(&cond), parse!(&then), Some(parse!(&els)))
            } else {
               Expr::If(parse!(&cond), parse!(&body), None)}
        } else if let Some(src) = src.strip_prefix("match ") {
            let (expr, pats) = surround!(src, "{", "}")?;
            let pats = serial!(&pats, |src| {
                let (head, ret) = split!(src, "=")?;
                let ret = Node::parse(&ret)?;
                if let(key, bind)) = split!(&head.trim(), SPACE) {
                    let name = Name::new(&key.to_lowercase())?;
                    (name, Some(Node::parse(&bind)?), ret);
                }else{
               (Name::new(&head.to_lowercase())?, None, ret)
            }});
           Expr::Match(parse!(&expr), pats)
        } else if let Some(src) = src.strip_prefix("while ") {
            let (cond, body) = split!(src, "do")?;
           Expr::While(parse!(&cond), parse!(&body))
        } else if let Some(src) = src.strip_prefix("for ") {
            let (head, body) = split!(src, "do")?;
            let (counter, array) = split!(&head, "=")?;
            Expr::For(parse!(&counter), parse!(&array), parse!(&body))
        } else if let Some(class) = src.strip_prefix("new ") {
            Expr::New(Type::parse(class)?)
        } else if let Some(expr) = src.strip_prefix("clone ") {
            Expr::Clone(parse!(expr))
        } else if let Some(expr) = src.strip_prefix("return ") {
           Expr::Return(parse!(expr))
        } else if src == "return" {
           Expr::Return(Box::new(Expr::Null(Type::Void)))
        } else if let Some(x) = surround!("{", src, "}") {
            let mut block = vec![];
            for line in lexer(x, "\n")? {
                let (line, _) = split!(&line, ";").unwrap_or((line, String::new()));
                if !line.trim().is_empty() {
                    block.push(Node::parse(&line)?);
                }
            }
           Expr::Block(block)
        } else if let Ok(tokens) = lexer(src, SPACE)
            && tokens.len() >= 3
        {
            let pos: usize = tokens.len() - 2;
            let lhs = parse!(&tokens[..pos].join(SPACE));
            let rhs = parse!(&tokens[pos + 1]);
            macro_rules! op {
                ($($op: pat => $expr: ident ,)*) => {
                    match tokens[pos].as_str() {
                        $($op =>Expr::$expr(lhs, rhs),)*
                        op => return Err(format!("unknown operator: {op}"))
                    }
                };
            }
            op!("+" => Add, "-" => Sub, "*" => Mul, "/" => Div, "%" => Mod, "==" => Eq, "!=" => Ne, ">" => Gt, "<" => Lt, ">=" => Ge, "<=" => Le, "&" => And, "|" => Or, "^" => Xor,)
        } else if src == "()" {
           Expr::Null(Type::Void)
        } else if let Some(expr) = surround!("(", src, ")") {
            Expr::parse(expr)
        } else if let Some(arr) = surround!("[", src, "]") {
            if let Ok((typ, len)) = split!(arr, ";") {
                 Expr::Init(Type::parse(&typ)?, parse!(&len));
            }else
           if let Ok(arr) = serial!(arr, Node::parse).try_into()  {
               Expr::Array(arr)
            }else{ return Err(format!("empty array: {src}"))}

        } else if let Ok(i) = src.parse::<i64>() {
           Expr::Integer(i)
        } else if let Ok(f) = src.parse::<f64>() {
           Expr::Float(Float(f))
        } else if let Some(bool) = src.strip_prefix("!") {
           Expr::Not(parse!(bool))
        } else if let Some(class) = src.strip_suffix("?") {
           Expr::Check(parse!(class))
        } else if let Ok((array, index)) = surround!(src, "[", "]") {
           Expr::Index(parse!(&array), parse!(&index))
        } else if let Ok(obj, key)= rsplit!(src, ".") {
            let obj = Node::parse(&obj)?;
            if let Ok(Expr::Call(func, arg)) = Node::parse(&key) {
                return Expr::Call(func.clone(), [vec![obj], arg].concat())
            }
           Expr::Member(Box::new(obj), Name::new(&key.to_lowercase())?)
        } else if let Ok((typ, key)) = split!(src, "::") {
            let typ = Type::parse(&typ)?;
            if let Ok((key, val)) = surround!(&key, "(", ")") {
                let name = Name::new(&key.to_lowercase())?;
               Expr::Enum(typ, name, parse!(&val))
            } else {
                let name = Name::new(&key.to_lowercase())?;
               Expr::Enum(typ, name, Box::new(Expr::Null(Type::Void)))
            }
        } else if let Ok((func, args)) = surround!(src, "(", ")") {
           Expr::Call(parse!(&func), serial!(&args, Node::parse))
        } else if let Some(text) = surround!("\"", src, "\"") {
           Expr::String(text.to_owned())
        } else if let Ok(b) = src.parse::<bool>() {
           Expr::Boolean(b)
        } else {
           Expr::Variable(Generic::parse(src)?)
        }))
    }
}

impl Type {
    pub fn parse(src: &str) -> Result<Type, String> {
        match src.trim() {
            "Int" =>Ok(Type::Integer),
            "Str" =>Ok(Type::String),
            "Bool" =>Ok(Type::Boolean),
            "Float" =>Ok(Type::Float),
            "Void" | "()" =>Ok(Type::Void),
            src => {
                if let Ok((ret, args)) = surround!(src, "(", ")") {
                    let (ret, args) = (Box::new(Type::parse(&ret)?), serial!(&args, Type::parse));
                  Ok( Type::Function(Lambda((vec![], ret), Some(args))))
                } else if let Some(typ) = surround!("[", src, "]") {
                   Ok(Type::Array(Box::new(Type::parse(typ)?)))
                } else {
                   Ok(Type::Class(Generic::parse(src)?))
                }
            }
        }
    }
}

impl Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let comma = |x: &[Type]| map!(x, |x: &Type| x.to_string()).join(", ");
        match self {
            Type::Integer => write!(f, "Int"),
            Type::String => write!(f, "Str"),
            Type::Boolean => write!(f, "Bool"),
            Type::Array(typ) => write!(f, "[{typ}]"),
            Type::Class(Generic(name, args)) if args.is_empty() => write!(f, "{name}"),
            Type::Class(Generic(name, args)) => write!(f, "{name}<{}>", comma(args)),
            Type::Function(Lambda((_, ret), Some(args))) => write!(f, "{ret}({})", comma(args)),
            Type::Function(Lambda((_, ret), None)) => write!(f, "{ret}()"),
            typ => write!(f, "{}", typ.as_ref()),
        }
    }
}

impl Debug for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mangle = |x: &[Type]| map!(x, |x: &Type| format!("_{x:?}")).concat();
        match self {
            Type::Array(typ) => write!(f, "Array_{typ:?}"),
            Type::Class(Generic(name, args)) if args.is_empty() => write!(f, "{name}"),
            Type::Class(Generic(name, args)) => write!(f, "{name}{}", mangle(args)),
            Type::Function(Lambda((_, ret), Some(args))) => write!(f, "Fn_{ret:?}{}", mangle(args)),
            Type::Function(Lambda((_, ret), None)) => write!(f, "Fn_{ret:?}"),
            typ => write!(f, "{typ}"),
        }
    }
}

impl Generic {
    fn parse(src: &str) -> Result<Generic, String> {
        match surround!("<", ">", src.trim()) {
            Some((var, args)) =>Generic(Name::new(var)?, serial!(args, Type::parse))),
            None =>Generic(Name::new(src.trim())?, vec![])),
        }
    }
}

impl Display for Generic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Generic(name, args) = self.clone();
        if args.is_empty() {
            return write!(f, "{name}");
        }
        let args = map!(args, Type::to_string).join(", ");
        write!(f, "{name}<{args}>")
    }
}
