use crate::*;

impl Define {
    pub fn declare(&self, ctx: &mut Context) {
        if let Define::Declare((Generic(name, _), _), _)
        | Define::Function((Generic(name, _), _), _)
        | Define::Symbol(name, _) = self
        {
            ctx.global.lib.insert(name.clone(), self.signature());
        }
    }

    pub fn infer(&mut self, ctx: &mut Context) -> Result<(Type, Define), String> {
        match self {
            Define::Function((Generic(name, params), args), (body, ret)) if params.is_empty() => {
                transaction!(ctx.local, {
                    ctx.local = Function {
                        scope: args.clone(),
                        ret: ret.solve(ctx),
                        ..Function::default()
                    };
                    let val = body.infer(ctx)?;
                    if ctx.local.ret != val {
                        return Err(format!("return: {ret} != {val}"));
                    }
                    ctx.table.insert(name.clone(), ctx.local.clone());
                    ctx.global.idx = 0;
                })?;
            }
            Define::Class(Generic(name, args), layout) => {
                let obj = (args.clone(), layout.clone());
                ctx.global.table.insert(name.clone(), obj);
            }
            Define::Symbol(name, _) | Define::Declare((Generic(name, _), _), _) => {
                ctx.global.extrn.insert(name.clone());
            }
            _ => (),
        }
        Ok((self.signature(), self.clone()))
    }

    fn signature(&self) -> Type {
        match self {
            Define::Function((Generic(_, params), args), (_, ret))
            | Define::Declare((Generic(_, params), args), ret) => Type::Function(Lambda(
                (params.clone(), Box::new(ret.clone())),
                Some(args.values().cloned().collect()),
            )),
            Define::Symbol(_, ret) => Type::Function(Lambda((vec![], Box::new(ret.clone())), None)),
            _ => Type::Void,
        }
    }
}

impl Expr {
    fn infer(&mut self, ctx: &mut Context) -> Result<Type, String> {
        macro_rules! infer {
            ($val: expr) => {{ $val.infer(ctx)? }};
        }
        macro_rules! typing {
            ($ret: expr) => {{
                let typ = $ret.solve(ctx).clone();
                ctx.local.typed.insert(self.clone(), typ.clone());
                Ok::<Type, String>(typ)
            }};
        }
        macro_rules! expand {
            ($val: expr) => {{ (*self = $val, infer!(self)).1 }};
        }
        macro_rules! op {
            ($typ: pat, $lhs: expr, $rhs: expr) => {{
                let op = &self.as_ref().to_lowercase();
                match (infer!($lhs), infer!($rhs)) {
                    (lhs, rhs) if lhs != rhs => Err(format!("{op} term: {lhs} != {rhs}")),
                    ($typ, ret @ $typ) => typing!(ret.clone()),
                    (typ, _) => typing!(expand!(Expr::Call(
                        Box::new(method!(&typ, op)),
                        vec![*$lhs.clone(), *$rhs.clone()],
                    ))),
                }
            }};
            ($typ: pat, $lhs: expr, $rhs: expr, $ret: expr) => {{ op!($typ, $lhs, $rhs).and_then(|_| typing!($ret.clone())) }};
        }
        let temp = Box::new(var!(format!("temp_{}", ctx.global.idx)));
        ctx.global.idx += 1;

        match self {
            Expr::Print(is_output, mut args) => {
                let fmt = map!({ &mut args }, |x| x.fmtgen(ctx))?.concat();
                let fmt = Expr::String(if *is_output { fmt + "\\n" } else { fmt });
                typing!(expand!(Expr::Call(
                    Box::new(var!(["g_strdup_printf", "printf"][*is_output as usize])),
                    [vec![fmt], args].concat(),
                )))
            }
            Expr::If(cond, then, els) => {
                if let Expr::Let(bind, check) = *cond.clone() {
                    return typing!(expand!(Expr::If(
                        Box::new(Expr::Check(check.clone())),
                        Box::new(Expr::Block(vec![Expr::Let(bind, check), **then])),
                        els.clone(),
                    )));
                }
                match (infer!(cond), infer!(then), els) {
                    (Type::Boolean, lhs, Some(rhs)) => match (lhs, infer!(rhs)) {
                        (lhs, rhs) if lhs == rhs => typing!(lhs),
                        (lhs, rhs) => Err(format!("if-else term: {lhs} != {rhs}")),
                    },
                    (Type::Boolean, _, None) => typing!(Type::Void),
                    (typ, _, _) => Err(format!("if-else test: Bool != {typ}")),
                }
            }
            Expr::Match(val, pats) => {
                let typ = infer!(val).solve(ctx);
                if let Type::Class(Generic(name, _)) = &typ
                    && let (_, Object::Enum(mut layout)) = ctx.global.table[name].clone()
                {
                    let _ = map!(pats, |(key, _, _)| layout.shift_remove(key));
                    if let Some((lacked, _)) = layout.first() {
                        return Err(format!("not covered: {name}.{lacked}"));
                    }
                } else {
                    return Err(format!("match: Enum != {typ}"));
                };
                let mut expr = Expr::Null(Type::Any);
                for (key, bind, ret) in pats {
                    let acc = Box::new(Expr::Member(val.clone(), key.clone()));
                    let case = match bind {
                        Some(bind) => Expr::Let(Box::new(bind.clone()), acc),
                        None => Expr::Check(acc),
                    };
                    expr = Expr::If(Box::new(case), Box::new(ret.clone()), Some(Box::new(expr)))
                }
                typing!(expand!(expr))
            }
            Expr::While(cond, body) => {
                if let Expr::Let(bind, check) = *cond.clone() {
                    return typing!(expand!(Expr::While(
                        Box::new(Expr::Check(check.clone())),
                        Box::new(Expr::Block(vec![Expr::Let(bind, check), **body])),
                    )));
                }
                match infer!(cond) {
                    Type::Boolean => typing!(infer!(body)),
                    typ => Err(format!("while-do test: Bool != {typ}")),
                }
            }
            Expr::For(cnt, arr, body) => {
                let typ = infer!(arr);
                let Type::Array(_) = typ else {
                    return Err(format!("not iterable: {typ}"));
                };
                let inc = Box::new(Expr::Add(temp.clone(), int!(1)));
                let each = Box::new(Expr::Block(vec![
                    Expr::Let(
                        cnt.clone(),
                        Box::new(Expr::Index(arr.clone(), temp.clone())),
                    ),
                    Expr::Let(temp.clone(), inc),
                    *body.clone(),
                ]));
                typing!(expand!(Expr::Block(vec![
                    Expr::Let(temp.clone(), int!(0)),
                    Expr::While(Box::new(Expr::Lt(temp.clone(), len!(arr))), each)
                ])))
            }
            Expr::Block(lines) => transaction!(ctx.local.scope, {
                let lines = map!({ lines }, |x| Ok(infer!(x)))?;
                let ret = lines.last().unwrap_or(&Type::Void);
                for (name, val) in &ctx.local.scope {
                    if let Some(typ) = ctx.local.var.get(name)
                        && typ != val
                    {
                        return Err(format!("duplicated {name}: {typ} != {val}"));
                    }
                    ctx.local.var.insert(name.clone(), val.clone());
                }
                typing!(ret.clone())
            })?,
            Expr::Return(mut val) => match (infer!(val), ctx.local.ret.solve(ctx)) {
                (val, ret) if ret == val => typing!(Type::Void),
                (val, ret) => Err(format!("return: {ret} != {val}")),
            },
            Expr::Call(func, args) => {
                let args = map!({ args }, |x| Ok(infer!(x)))?;
                if let Some(obj) = args.first() {
                    ctx.local.class = Some(obj.clone());
                }
                match infer!(func) {
                    Type::Function(Lambda((_, ret), Some(params))) => {
                        for (param, arg) in params.iter().zip(&args) {
                            if param.solve(ctx) != *arg {
                                return Err(format!("argument: {param} != {arg}"));
                            }
                        }
                        match (params.len(), args.len()) {
                            (pl, al) if pl == al => typing!(*ret),
                            (pl, al) => Err(format!("argument: {pl} != {al}")),
                        }
                    }
                    Type::Function(Lambda((_, ret), None)) => typing!(*ret),
                    typ => Err(format!("not callable: {typ}")),
                }
            }
            Expr::Variable(Generic(name, mut args)) => {
                if let Some(class) = &ctx.local.class {
                    let name = name.class(&class.remove_generic());
                    if ctx.global.lib.contains_key(&name) {
                        args.append(&mut class.generic_args());
                        return typing!(expand!(Expr::Variable(Generic(name, args.to_vec()))));
                    }
                    ctx.local.class = None;
                }
                if let Some(typ) = ctx.global.lib.get(name).cloned() {
                    let args = if name.is_generic() { vec![] } else { args };
                    let var = Expr::Variable(Generic(name.clone(), map!(args, |x| x.solve(ctx))));
                    ctx.local.used.insert(name.clone());
                    (self != &var).then(|| Ok::<_, String>(expand!(var)));
                    typing!(typ.mono(ctx, Generic(name.clone(), args))?)
                } else if let Some(typ) = ctx.local.scope.get(name) {
                    typing!(typ.solve(ctx))
                } else {
                    Err(format!("undefined: {name}"))
                }
            }
            Expr::Let(name, val) => match &*name.clone() {
                Expr::Variable(Generic(name, _)) => {
                    let val = infer!(val);
                    if let Some(typ) = ctx.local.scope.get(name) {
                        if val != typ.solve(ctx) {
                            return Err(format!("{name}: {typ} != {val}"));
                        }
                    } else {
                        ctx.local.scope.insert(name.clone(), val.clone());
                    }
                    typing!(Type::Void)
                }
                acc @ Expr::Index(arr, idx) => {
                    expand!(Expr::Write(round!(arr, idx), val.clone(), arr.clone()));
                    match (infer!(val), infer!(acc)) {
                        (val, typ) if val == typ => typing!(Type::Void),
                        (val, typ) => Err(format!("array: {typ} != {val}")),
                    }
                }
                acc @ Expr::Member(obj, key) => {
                    let [typ, rhs] = [infer!(acc), infer!(val)];
                    let Generic(name, _) = &infer!(obj).unwrap_class();
                    if typ != rhs {
                        return Err(format!("{name}.{key}: {typ} != {rhs}"));
                    }
                    match &ctx.global.table[name] {
                        (_, Object::Struct(layout)) => {
                            let base = int!(layout.get_index_of(key).unwrap());
                            expand!(Expr::Write(base, val.clone(), obj.clone()));
                        }
                        (_, Object::Enum(layout)) => {
                            let tag = layout.get_index_of(key).unwrap();
                            expand!(Expr::Block(vec![
                                Expr::Write(int!(0), int!(tag), obj.clone()),
                                Expr::Write(int!(8), val.clone(), obj.clone()),
                            ]));
                        }
                    }
                    typing!(Type::Void)
                }
                other => Err(format!("assign target: {}", infer!(other))),
            },
            Expr::Array(array) => {
                let init = Box::new(Expr::Init(infer!(array[0]), int!(array.len())));
                let mut expr = vec![Expr::Let(temp.clone(), init)];
                for (idx, val) in array.iter().enumerate() {
                    let acc = Box::new(Expr::Index(temp.clone(), int!(idx)));
                    expr.push(Expr::Let(acc, Box::new(val.clone())));
                }
                typing!(expand!(Expr::Block([expr, vec![*temp]].concat())))
            }
            Expr::Index(mut arr, mut idx) => match (infer!(arr), infer!(idx)) {
                (Type::Array(typ), Type::Integer) => {
                    expand!(Expr::Read(round!(arr, idx), *typ.clone(), arr.clone()));
                    typing!(*typ.clone())
                }
                (typ, idx) => Err(format!("no index: {typ}[{idx}]")),
            },
            Expr::Len(obj) => typing!(expand!(match infer!(obj) {
                Type::String => Expr::Call(Box::new(var!("strlen")), vec![*obj.clone()]),
                Type::Array(_) => Expr::Read(int!(0), Type::Integer, obj.clone()),
                typ => return Err(format!("no length: {typ}")),
            })),
            Expr::New(class) => {
                let Type::Class(generic) = class.clone() else {
                    return Err(format!("undefined: {class}"));
                };
                let typ = class.mono(ctx, generic)?;
                expand!(new!(*int!(typ.size(ctx) / 8)));
                typing!(typ.solve(ctx))
            }
            Expr::Enum(typ, key, val) => {
                let init = Expr::Let(temp.clone(), Box::new(Expr::New(typ.clone())));
                let acc = Expr::Let(Box::new(Expr::Member(temp.clone(), key.clone())), *val);
                typing!(expand!(Expr::Block(vec![init, acc, *temp])))
            }
            Expr::Member(obj, ref key) => {
                let typ = infer!(obj);
                let Type::Class(name) = &typ else {
                    return match key.to_string().as_str() {
                        "len" => typing!(expand!(Expr::Len(obj))),
                        key => Err(format!("undefined: {typ}.{key}")),
                    };
                };
                let unify = &name.generic();
                if !ctx.global.table.contains_key(unify) {
                    infer!(Expr::New(typ.clone()));
                }
                let (_, class) = ctx.global.table[unify].clone();
                let (Object::Struct(layout) | Object::Enum(layout)) = &class;
                let Some(typ) = layout.get(key).cloned() else {
                    return Err(format!("undefined: {name}.{key}"));
                };
                match class {
                    Object::Struct(layout) => {
                        let base = int!(layout.get_index_of(key).unwrap());
                        expand!(Expr::Read(base, typ.clone(), obj.clone()))
                    }
                    Object::Enum(_) => expand!(Expr::If(
                        Box::new(Expr::Check(Box::new(self.clone()))),
                        Box::new(Expr::Read(int!(8), typ.clone(), obj.clone())),
                        Some(Box::new(Expr::Null(typ.clone())))
                    )),
                };
                typing!(typ.solve(ctx))
            }
            Expr::Check(mut expr) => {
                if let Expr::Member(mut obj, key) = *expr.clone()
                    && let Type::Class(Generic(name, _)) = &infer!(obj)
                    && let Some((_, Object::Enum(layout))) = ctx.global.table.get(name)
                {
                    let Some(tag) = layout.get_index_of(&key) else {
                        return Err(format!("undefined: {name}.{key}"));
                    };
                    let load = Expr::Read(int!(0), Type::Integer, obj.clone());
                    expand!(Expr::Eq(int!(tag), Box::new(load)));
                    return typing!(Type::Boolean);
                }
                match infer!(expr) {
                    Type::Class(_) => typing!(Type::Boolean),
                    typ => Err(format!("not null-checkable: {typ}")),
                }
            }
            Expr::Init(typ, len) => {
                expand!(new!(Expr::Add(len.clone(), int!(1))));
                typing!(Type::Array(Box::new(typ.clone())))
            }
            Expr::Read(mut offset, _, mut addr) | Expr::Write(mut offset, _, mut addr) => {
                infer!(addr);
                let typ = match self {
                    Expr::Read(_, typ, _) => typ.clone(),
                    Expr::Write(_, val, _) => infer!(val),
                    _ => unreachable!(),
                };
                match infer!(offset) {
                    Type::Integer => typing!(typ),
                    typ => Err(format!("not address: {typ}")),
                }
            }
            Expr::Clone(expr) => {
                let typ = infer!(expr);
                let bound = Box::new(Expr::Add(len!(expr), int!(1)));
                let (init, size) = match typ.clone() {
                    Type::Array(typ) => (Expr::Init(*typ, len!(expr)), Expr::Mul(bound, int!(8))),
                    Type::Class(_) => (Expr::New(typ.clone()), *int!(typ.size(ctx))),
                    typ => return Err(format!("not clonable: {typ}")),
                };
                let arg = vec![*temp.clone(), *expr.clone(), size];
                typing!(expand!(Expr::Block(vec![
                    Expr::Let(temp.clone(), Box::new(init)),
                    Expr::Call(Box::new(var!("memcpy", typ.clone())), arg),
                    *temp.clone()
                ])))
            }
            Expr::Null(typ) => {
                expand!(Expr::Block(vec![Expr::Float(Float::from(0.0)), *int!(0)]));
                typing!(typ.solve(ctx))
            }
            Expr::Integer(_) => typing!(Type::Integer),
            Expr::Float(_) => typing!(Type::Float),
            Expr::String(_) => typing!(Type::String),
            Expr::Boolean(val) => {
                expand!(*int!(if *val { 1 } else { 0 }));
                typing!(Type::Boolean)
            }
            Expr::Add(mut lhs, mut rhs)
            | Expr::Sub(mut lhs, mut rhs)
            | Expr::Mul(mut lhs, mut rhs)
            | Expr::Div(mut lhs, mut rhs) => op!(Type::Integer | Type::Float, lhs, rhs),
            Expr::Mod(mut lhs, mut rhs) => {
                infer!(Expr::Div(lhs.clone(), rhs.clone()));
                op!(Type::Integer, lhs, rhs)
            }
            Expr::Eq(mut lhs, mut rhs)
            | Expr::Ne(mut lhs, mut rhs)
            | Expr::Gt(mut lhs, mut rhs)
            | Expr::Lt(mut lhs, mut rhs)
            | Expr::Ge(mut lhs, mut rhs)
            | Expr::Le(mut lhs, mut rhs) => op!(Type::Integer, lhs, rhs, Type::Boolean),
            Expr::And(mut lhs, mut rhs)
            | Expr::Or(mut lhs, mut rhs)
            | Expr::Xor(mut lhs, mut rhs) => {
                op!(Type::Boolean, lhs, rhs)
            }
            Expr::Not(rhs) => {
                let lhs = &Box::new(Expr::Null(Type::Boolean));
                op!(Type::Boolean, lhs, rhs)
            }
        }
    }

    fn fmtgen(&mut self, ctx: &mut Context) -> Result<String, String> {
        macro_rules! custom {
            ($fmter: expr) => {{
                *self = Expr::Call(Box::new($fmter), vec![self.clone()]);
                self.fmtgen(ctx)
            }};
        }
        match self.infer(ctx)? {
            Type::Integer => Ok(String::from("%ld")),
            Type::String => Ok(String::from("%s")),
            Type::Float => Ok(String::from("%g")),
            Type::Array(typ) => custom!(var!("Vec", *typ)),
            typ => custom!(method!(typ, "print")),
        }
    }
}

impl Type {
    fn mono(&self, ctx: &mut Context, Generic(ref name, args): Generic) -> Result<Type, String> {
        let (mut typ, ref args) = (self.solve(ctx), map!(args, |x| x.solve(ctx)));
        let mangle = Generic(name.clone(), args.clone()).generic();
        match typ.clone() {
            Type::Function(Lambda((params, _), _)) if !params.is_empty() => {
                let mut alias = IndexMap::new();
                for (param, arg) in params.iter().zip(args) {
                    alias.insert(param.clone(), arg.clone());
                    typ = typ.rewrite(param, arg);
                }
                let mut unify = ctx.global.def[name].clone();
                if let Define::Function((_, params), _) | Define::Declare((_, params), _) = &unify
                    && let Type::Function(Lambda((_, ret), Some(args))) = typ.clone()
                {
                    let typ = params.keys().cloned().zip(args).collect();
                    let head = (Generic(mangle.clone(), vec![]), typ);
                    unify = match unify.clone() {
                        Define::Function(_, (body, _)) => Define::Function(head, (body, *ret)),
                        _ => Define::Declare(head, *ret),
                    };
                };
                transaction!(ctx.global.alias, {
                    ctx.global.alias = alias.clone();
                    if let Define::Function(_, _) = unify {
                        (typ, unify) = unify.infer(ctx)?;
                    }
                    ctx.local.used.insert(mangle.clone());
                    ctx.global.def.insert(mangle, unify.clone());
                })?
            }
            Type::Class(Generic(ref name, args)) => {
                let Some((params, table)) = ctx.global.table.get(name) else {
                    dbg!(&ctx.global.table);
                    return Err(format!("undefined: {name}"));
                };
                let (Object::Enum(mut layout) | Object::Struct(mut layout)) = table.clone();
                for (_, field) in layout.iter_mut() {
                    for (arg, param) in args.iter().zip(params) {
                        *field = field.rewrite(param, arg);
                    }
                }
                let unify = match table {
                    Object::Enum(_) => Object::Enum(layout),
                    Object::Struct(_) => Object::Struct(layout),
                };
                ctx.global.table.insert(mangle.clone(), (vec![], unify));
            }
            _ => (),
        }
        Ok(typ.solve(ctx))
    }

    fn rewrite(&self, old: &Type, new: &Type) -> Type {
        if self == old {
            return new.clone();
        }
        match self.clone() {
            Type::Function(Lambda((typ, ret), args)) => Type::Function(Lambda(
                (typ, Box::new(ret.rewrite(old, new))),
                args.map(|args| map!(args, |x| x.rewrite(old, new))),
            )),
            Type::Class(Generic(name, args)) => {
                Type::Class(Generic(name, map!(args, |x| x.rewrite(old, new))))
            }
            Type::Array(typ) => Type::Array(Box::new(typ.rewrite(old, new))),
            _ => self.clone(),
        }
    }

    fn remove_generic(&self) -> Type {
        match self {
            Type::Class(Generic(name, _removed)) => Type::Class(Generic(name.clone(), vec![])),
            Type::Array(typ) => Type::Array(Box::new(typ.remove_generic())),
            _ => self.clone(),
        }
    }

    fn generic_args(&self) -> Vec<Type> {
        match self {
            Type::Class(Generic(_, generic)) => generic.clone(),
            _ => vec![],
        }
    }

    fn solve(&self, ctx: &Context) -> Type {
        let alias = ctx.global.alias.iter();
        alias.fold(self.clone(), |typ, (old, new)| typ.rewrite(old, new))
    }

    fn size(&self, ctx: &Context) -> usize {
        let Generic(ref name, _) = self.clone().unwrap_class();
        match &ctx.global.table[name] {
            (_, Object::Struct(layout)) => layout.len() * 8,
            (_, Object::Enum(_)) => 16,
        }
    }
}
