use crate::*;

impl Define {
    pub fn compile(program: &[Define]) -> Result<String, String> {
        macro_rules! name {
            ($define: expr) => {
                match $define.clone() {
                    Define::Function((Generic(name, _), _), _) => name,
                    Define::Declare((Generic(name, _), _), _) => name,
                    Define::Class(Generic(name, _), _) => name,
                    Define::Symbol(name, _) => name,
                }
            };
        }
        let ctx = &mut Context::default();
        ctx.global.def = program.iter().map(|x| (name!(x), x.clone())).collect();
        let _ = map!(ctx.global.def.clone(), |(_, func)| func.declare(ctx));

        for (name, mut define) in ctx.global.def.clone() {
            let (_, transformed) = define.infer(ctx)?;
            ctx.global.def.insert(name, transformed);
        }
        let valid = Define::reach(&Name::new("main")?, ctx);
        ctx.global.used = valid.into_iter().collect();

        let asm = map!(ctx.global.def.clone(), |(_, func)| func.emit(ctx)).concat();
        let ext = filter!(&ctx.global.extrn, |x| ctx.global.used.contains(*x));
        let lib = map!(ext, |lib| format!("\textern {lib}\n")).concat();

        let data = format!("section .data\n{}\n", ctx.global.data);
        Ok(format!("{data}section .text\n\tglobal main\n{lib}\n{asm}"))
    }

    pub fn reach(name: &Name, ctx: &mut Context) -> Vec<Name> {
        let used = match ctx.table.get(name).cloned() {
            Some(func) => map!(filter!(func.used, |x| name != x), |x| Define::reach(x, ctx)),
            None => vec![],
        };
        [used.concat(), vec![name.clone()]].concat()
    }

    pub const ABI: [&str; 6] = ["rdi", "rsi", "rdx", "rcx", "r8", "r9"];

    fn emit(&self, ctx: &mut Context) -> String {
        let Define::Function((Generic(name, params), args), (body, _)) = self else {
            return String::default();
        };
        if !params.is_empty() || !ctx.global.used.contains(name) {
            return String::default();
        }
        ctx.local = ctx.table[name].clone();
        let (mut ptr, mut alloc) = (8, String::new());
        let (mut idx, mut xmm) = (0, 0);
        for (arg, (_, typ)) in args.iter().enumerate() {
            let arg = (arg as isize - 4) * 8;
            if typ == &Type::Float {
                if xmm < 8 {
                    alloc += &format!("\tmovsd [rbp-{ptr}], xmm{xmm}\n")
                } else {
                    alloc += &format!("\tmovsd xmm0, [rbp+{arg}]\n\tmovsd [rbp-{ptr}], xmm0\n")
                };
                xmm += 1;
            } else {
                match Define::ABI.get(idx) {
                    Some(reg) => alloc += &format!("\tmov [rbp-{ptr}], {reg}\n"),
                    None => alloc += &format!("\tmov rax, [rbp+{arg}]\n\tmov [rbp-{ptr}], rax\n"),
                }
                idx += 1;
            }
            ptr += 8;
        }
        let body = body.emit(ctx);
        ctx.table.insert(name.clone(), ctx.local.clone());

        let size = ctx.local.var.len() * 8;
        let frame = format!(
            "\tpush rbp\n\tmov rbp, rsp\n\tsub rsp, {}\n",
            if size % 16 == 0 { size } else { size + 8 }
        );
        format!("{name}:\n{frame}{alloc}{body}\tleave\n\tret\n\n")
    }
}

impl Expr {
    fn emit(&self, ctx: &mut Context) -> String {
        macro_rules! emit {
            ($ast: expr) => {{ $ast.clone().emit(ctx) }};
        }
        macro_rules! code {
            () => {
                if let Some(expr) = ctx.local.expand.get(self) {
                    return emit!(expr);
                }
            };
        }
        macro_rules! op {
            ($asm: literal, $lhs: expr, $rhs: expr) => {{
                let [n, m, asm] = [emit!($lhs), emit!($rhs), $asm.to_string()];
                match typ!(&**$rhs) {
                    Type::Integer | Type::Boolean => format!("{n}\tpush rax\n{m}\tmov r10, rax\n\tpop rax\n\t{} rax, r10\n", asm.replace("mul", "imul")),
                    Type::Float => format!("{n}\tsub rsp, 8\n\tmovsd [rsp], xmm0\n{m}\tmovsd xmm1, xmm0\n\tmovsd xmm0, [rsp]\n\tadd rsp, 8\n\t{asm}sd xmm0, xmm1\n"),
                    _ => emit!(expr!(self)),
                }
            }};
        }
        macro_rules! cmp {
            ($op: literal, $lhs: expr , $rhs: expr) => {{
                let [test, op] = [op!("cmp", $lhs, $rhs), $op.to_string()];
                format!("{test}\tset{op} al\n\tmovzx rax, al\n")
            }};
        }
        macro_rules! label {
            () => {{
                let unique = ctx.global.idx;
                ctx.global.idx += 1;
                format!(".L{unique}")
            }};
        }
        macro_rules! typ {
            ($expr: expr) => {{ ctx.local.typed[$expr].clone() }};
        }
        macro_rules! expr {
            ($expr: expr) => {{ ctx.local.expand[$expr].clone() }};
        }

        match self {
            Expr::If(cond, then, None) => {
                let (_, a, cond, then) = (code!(), label!(), emit!(cond), emit!(then));
                format!("{cond}\tcmp rax, 0\n\tje {a}\n{then}{a}:\n")
            }
            Expr::If(cond, then, Some(els)) => {
                let (_, a, b) = (code!(), label!(), label!());
                let (cond, then, els) = (emit!(cond), emit!(then), emit!(els));
                format!("{cond}\tcmp rax, 0\n\tje {b}\n{then}\tjmp {a}\n{b}:\n{els}{a}:\n")
            }
            Expr::While(test, body) => {
                let (_, a, b, test, body) = (code!(), label!(), label!(), emit!(test), emit!(body));
                format!("{a}:\n{test}\tcmp rax, 0\n\tje {b}\n{body}\tjmp {a}\n{b}:\n")
            }
            Expr::Block(lines) => map!(&lines, |code| emit!(code)).concat(),
            Expr::Return(val) => format!("{}\tleave\n\tret\n", emit!(val)),
            Expr::Call(func, args) => {
                let mut push = String::new();
                for arg in args.iter().rev() {
                    push += &emit!(arg);
                    push += match typ!(arg) {
                        Type::Float => "\tsub rsp, 8\n\tmovsd [rsp], xmm0\n",
                        _ => "\tpush rax\n",
                    };
                }
                let mut mov = String::new();
                let (mut idx, mut xmm) = (0, 0);
                for arg in args.iter() {
                    if typ!(arg) == Type::Float {
                        if xmm < 8 {
                            mov += &format!("\tmovsd xmm{xmm}, [rsp]\n\tadd rsp, 8\n")
                        }
                        xmm += 1;
                    } else {
                        if let Some(reg) = Define::ABI.get(idx) {
                            mov += &format!("\tpop {reg}\n");
                        }
                        idx += 1;
                    }
                }
                let (func, len) = (emit!(func), emit!(Expr::Integer(xmm)));
                format!("{push}{mov}{func}\tmov r10, rax\n{len}\tcall r10\n")
            }
            Expr::Variable(var @ Generic(name, _)) => {
                let (_, env) = (code!(), &ctx.local.var);
                if let Some(addr) = env.get_index_of(name) {
                    let (typ, addr) = (env[name].clone(), (addr + 1) * 8);
                    match typ {
                        Type::Float => format!("\tmovsd xmm0, [rbp-{addr}]\n"),
                        _ => format!("\tmov rax, [rbp-{addr}]\n"),
                    }
                } else {
                    let is_user = !ctx.global.extrn.contains(name);
                    let name = if is_user { var.generic() } else { name.clone() };
                    format!("\tlea rax, [{name}]\n",)
                }
            }
            Expr::Let(name, val) => match &**name {
                Expr::Variable(Generic(name, _)) => {
                    let env = ctx.local.var.clone();
                    let (typ, idx) = (&env[name], env.get_index_of(name).unwrap());
                    let (val, addr) = (emit!(val), (idx + 1) * 8);
                    match typ {
                        Type::Float => format!("{val}\tmovsd [rbp-{addr}], xmm0\n"),
                        _ => format!("{val}\tmov [rbp-{addr}], rax\n"),
                    }
                }
                _ => emit!(expr!(self)),
            },
            Expr::Init(_, len) => {
                let (len, new) = (emit!(len), emit!(expr!(self)));
                format!("{new}\tpush rax\n{len}\tmov r10, rax\n\tpop rax\n\tmov qword [rax], r10\n")
            }
            Expr::Check(obj) => {
                let (_, obj) = (code!(), emit!(obj));
                format!("{obj}\tcmp rax, 0\n\tsetne al\n\tmovzx rax, al\n")
            }
            Expr::Read(offset, typ, addr) => {
                let [guard, addr, offset] = [label!(), emit!(addr), emit!(offset)];
                format!(
                    "{addr}\tpxor xmm0, xmm0\n\tcmp rax, 0\n\tje {guard}\n\tpush rax\n{offset}\tpop r10\n\tlea rax, [r10+rax*8]\n{}{guard}:\n",
                    match typ {
                        Type::Float => "\tmovsd xmm0, [rax]\n",
                        _ => "\tmov rax, [rax]\n",
                    }
                )
            }
            Expr::Write(offset, val, addr) => {
                let [guard, addr, offset, val] = [label!(), emit!(addr), emit!(offset), emit!(val)];
                format!(
                    "{addr}\tpxor xmm0, xmm0\n\tcmp rax, 0\n\tje {guard}\n\tpush rax\n{offset}\tpop r10\n\tlea r10, [r10+rax*8]\n\tpush r10\n{val}\tpop r10\n{}{guard}:\n",
                    match typ!(self) {
                        Type::Float => "\tmovsd [r10], xmm0\n",
                        _ => "\tmov [r10], rax\n",
                    }
                )
            }
            Expr::Integer(0) => String::from("\txor rax, rax\n"),
            Expr::Integer(val) => format!("\tmov rax, {val}\n"),
            Expr::Float(Float(0.0)) => String::from("\tpxor xmm0, xmm0\n"),
            Expr::Float(val) => {
                let name = format!("F{}", label!());
                ctx.global.data += &format!("\t{name} dq {val:?}\n");
                format!("\tmovsd xmm0, [{name}]\n")
            }
            Expr::String(val) => {
                let val = format!("\"{val}\", 0")
                    .replace("\\t", "\", 9, \"")
                    .replace("\\n", "\", 10, \"")
                    .replace("\\r", "\", 13, \"")
                    .replace("\\\"", "\", 34, \"")
                    .replace("\"\", ", "");
                let name = format!("S{}", label!());
                ctx.global.data += &format!("\t{name} db {val}\n");
                format!("\tmov rax, {name}\n")
            }
            Expr::Add(lhs, rhs) => op!("add", lhs, rhs),
            Expr::Sub(lhs, rhs) => op!("sub", lhs, rhs),
            Expr::Mul(lhs, rhs) => op!("mul", lhs, rhs),
            Expr::Div(lhs, rhs) if typ!(self) == Type::Float => op!("div", lhs, rhs),
            Expr::Div(lhs, rhs) => {
                let (_, lhs, rhs) = (code!(), emit!(lhs), emit!(rhs));
                format!("{lhs}\tpush rax\n{rhs}\tmov rsi, rax\n\tpop rax\n\tcqo\n\tidiv rsi\n")
            }
            Expr::Mod(lhs, rhs) => {
                let (_, div) = (code!(), emit!(Expr::Div(lhs.clone(), rhs.clone())));
                format!("{div}\tadd rdx, rsi\n\tmov rax, rdx\n\tcqo\n\tidiv rsi\n\tmov rax, rdx\n")
            }
            Expr::Eq(lhs, rhs) => cmp!("e", lhs, rhs),
            Expr::Ne(lhs, rhs) => cmp!("ne", lhs, rhs),
            Expr::Gt(lhs, rhs) => cmp!("g", lhs, rhs),
            Expr::Lt(lhs, rhs) => cmp!("l", lhs, rhs),
            Expr::Ge(lhs, rhs) => cmp!("ge", lhs, rhs),
            Expr::Le(lhs, rhs) => cmp!("le", lhs, rhs),
            Expr::And(lhs, rhs) => op!("and", lhs, rhs),
            Expr::Or(lhs, rhs) => op!("or", lhs, rhs),
            Expr::Xor(lhs, rhs) => op!("xor", lhs, rhs),
            Expr::Not(val) => format!("{}\tcmp rax, 0\n\tsete al\n\tmovzx rax, al\n", emit!(val)),
            _ => emit!(expr!(self)),
        }
    }
}

impl PartialEq for Type {
    fn eq(&self, other: &Type) -> bool {
        match (self, other) {
            (_, Type::Any) => true,
            (Type::Integer, Type::Integer)
            | (Type::Float, Type::Float)
            | (Type::String, Type::String)
            | (Type::Boolean, Type::Boolean)
            | (Type::Void, Type::Void) => true,
            (Type::Array(lhs), Type::Array(rhs)) => lhs == rhs,
            (Type::Class(lhs), Type::Class(rhs)) => lhs == rhs,
            (Type::Function(lhs), Type::Function(rhs)) => lhs == rhs,
            _ => false,
        }
    }
}

impl Generic {
    pub fn generic(&self) -> Name {
        let Generic(name, args) = self.clone();
        args.iter().fold(name, |name, typ| name.generic(typ))
    }
}

#[macro_export]
macro_rules! transaction {
    ($ctx: expr, $inner_process: block) => {{
        let temp = $ctx.clone();
        let ret = (|| Ok::<_, String>($inner_process))();
        $ctx = temp;
        ret
    }};
}
#[macro_export]
macro_rules! rewrite {
    ($x: expr) => {{
        *self = $x.clone();
        $x
    }};
}

#[macro_export]
macro_rules! new {
    ($layout: expr) => {{ Expr::Call(Box::new(var!("calloc")), vec![$layout, Expr::Integer(8)]) }};
}
#[macro_export]
macro_rules! int {
    ($val: expr) => {{ Box::new(Expr::Integer($val as i64)) }};
}
#[macro_export]
macro_rules! len {
    ($arr: expr) => {{ Box::new(Expr::Len($arr.clone())) }};
}
#[macro_export]
macro_rules! round {
    ($arr: expr, $idx: expr) => {{
        let idx = Box::new(Expr::Mod($idx.clone(), len!($arr)));
        Box::new(Expr::Add(idx, Box::new(Expr::Integer(1))))
    }};
}

#[macro_export]
macro_rules! map {
    ($arr: block, $f: expr) => {{ $arr.iter_mut().map($f).collect::<Result<Vec<_>, String>>() }};
    ($arr: expr, $f: expr) => {{ $arr.iter().map($f).collect::<Vec<_>>() }};
}
#[macro_export]
macro_rules! filter {
    ($arr: expr, $func: expr) => {{ $arr.into_iter().filter($func).collect::<Vec<_>>() }};
}

#[macro_export]
macro_rules! var {
    ($name: expr) => {{ Expr::Variable(Generic(Name($name.to_string()), vec![])) }};
    ($name: expr, $arg: expr) => {{ Expr::Variable(Generic(Name($name.to_string()), vec![$arg])) }};
}
#[macro_export]
macro_rules! method {
    ($typ: expr, $name: expr) => {{
        let name = Name::new($name)?.class(&$typ.remove_generic());
        Expr::Variable(Generic(name, $typ.generic_args()))
    }};
}
