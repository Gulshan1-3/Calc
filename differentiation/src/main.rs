use bumpalo::Bump;
use std::str::Chars;

#[derive(Debug)]
enum Expr<'a> {
    Var(&'a str),
    Const(f64),
    Add(&'a Expr<'a>, &'a Expr<'a>),
    Sub(&'a Expr<'a>, &'a Expr<'a>),
    Mul(&'a Expr<'a>, &'a Expr<'a>),
    Div(&'a Expr<'a>, &'a Expr<'a>),
    Pow(&'a Expr<'a>, &'a Expr<'a>),
    Sin(&'a Expr<'a>),
    Cos(&'a Expr<'a>),
}

impl<'a> Expr<'a> {
    fn diff(&self, arena: &'a Bump, var: &str) -> &'a Expr<'a> {
        use Expr::*;
        match self {
            Const(_) => arena.alloc(Const(0.0)),
            Var(v) if *v == var => arena.alloc(Const(1.0)),
            Var(_) => arena.alloc(Const(0.0)),

            Add(a, b) => arena.alloc(Add(a.diff(arena, var), b.diff(arena, var))),
            Sub(a, b) => arena.alloc(Sub(a.diff(arena, var), b.diff(arena, var))),

            Mul(a, b) => {
                // (a*b)' = a'*b + a*b'
                let left = arena.alloc(Mul(a.diff(arena, var), b));
                let right = arena.alloc(Mul(a, b.diff(arena, var)));
                arena.alloc(Add(left, right))
            }

            Div(a, b) => {
                // (a/b)' = (a'*b - a*b') / b^2
                let num_left = arena.alloc(Mul(a.diff(arena, var), b));
                let num_right = arena.alloc(Mul(a, b.diff(arena, var)));
                let numerator = arena.alloc(Sub(num_left, num_right));
                let denom = arena.alloc(Pow(b, arena.alloc(Const(2.0))));
                arena.alloc(Div(numerator, denom))
            }

            Pow(base, exp) => match **exp {
                Const(n) => {
                    // (x^n)' = n*x^(n-1)
                    let new_exp = arena.alloc(Const(n - 1.0));
                    let power = arena.alloc(Pow(base, new_exp));
                    let coeff = arena.alloc(Const(n));
                    arena.alloc(Mul(coeff, power))
                }
                _ => panic!("Unsupported power rule (only const exponents supported)"),
            },

            Sin(a) => {
                // (sin u)' = cos(u) * u'
                let inner = a.diff(arena, var);
                arena.alloc(Mul(arena.alloc(Cos(a)), inner))
            }

            Cos(a) => {
                // (cos u)' = -sin(u) * u'
                let inner = a.diff(arena, var);
                let neg_sin = arena.alloc(Mul(arena.alloc(Const(-1.0)), arena.alloc(Sin(a))));
                arena.alloc(Mul(neg_sin, inner))
            }
        }
    }
}


struct Parser<'a, 'b> {
    input: Chars<'a>,
    arena: &'b Bump,
    current: Option<char>,
}

impl<'a, 'b> Parser<'a, 'b> {
    fn new(input: &'a str, arena: &'b Bump) -> Self {
        let mut p = Parser { input: input.chars(), arena, current: None };
        p.advance();
        p
    }

    fn advance(&mut self) {
        self.current = self.input.next();
        // ✅ Skip whitespace automatically
        while self.current == Some(' ') {
            self.current = self.input.next();
        }
    }

    fn expect(&mut self, expected: char) {
        if self.current == Some(expected) {
            self.advance();
        } else {
            panic!("Expected '{}', found {:?}", expected, self.current);
        }
    }

    fn expect_str(&mut self, s: &str) {
        for ch in s.chars() {
            self.expect(ch);
        }
    }

    fn parse(&mut self) -> &'b Expr<'b> {
        self.parse_add_sub()
    }

    fn parse_add_sub(&mut self) -> &'b Expr<'b> {
        let mut node = self.parse_mul_div();
        while let Some(op) = self.current {
            match op {
                '+' | '-' => {
                    self.advance();
                    let rhs = self.parse_mul_div();
                    node = match op {
                        '+' => self.arena.alloc(Expr::Add(node, rhs)),
                        '-' => self.arena.alloc(Expr::Sub(node, rhs)),
                        _ => unreachable!(),
                    };
                }
                _ => break,
            }
        }
        node
    }

    fn parse_mul_div(&mut self) -> &'b Expr<'b> {
        let mut node = self.parse_pow();
        while let Some(op) = self.current {
            match op {
                '*' | '/' => {
                    self.advance();
                    let rhs = self.parse_pow();
                    node = match op {
                        '*' => self.arena.alloc(Expr::Mul(node, rhs)),
                        '/' => self.arena.alloc(Expr::Div(node, rhs)),
                        _ => unreachable!(),
                    };
                }
                _ => break,
            }
        }
        node
    }

    fn parse_pow(&mut self) -> &'b Expr<'b> {
        let mut node = self.parse_primary();
        while let Some('^') = self.current {
            self.advance();
            let rhs = self.parse_primary();
            node = self.arena.alloc(Expr::Pow(node, rhs));
        }
        node
    }

    fn parse_primary(&mut self) -> &'b Expr<'b> {
        match self.current {
            Some('s') => {
                self.expect_str("sin");
                self.expect('(');
                let expr = self.parse();
                self.expect(')');
                self.arena.alloc(Expr::Sin(expr))
            }
            Some('c') => {
                self.expect_str("cos");
                self.expect('(');
                let expr = self.parse();
                self.expect(')');
                self.arena.alloc(Expr::Cos(expr))
            }
            Some('x') => {
                self.advance();
                self.arena.alloc(Expr::Var("x"))
            }
            Some('0'..='9') => {
                let mut num = String::new();
                while let Some(c @ '0'..='9') = self.current {
                    num.push(c);
                    self.advance();
                }
                let val: f64 = num.parse().unwrap();
                self.arena.alloc(Expr::Const(val))
            }
            Some('(') => {
                self.advance();
                let expr = self.parse();
                self.expect(')');
                expr
            }
            _ => panic!("Unexpected token {:?}", self.current),
        }
    }
}

fn main() {
    let arena = Bump::new();

    // Example expressions:
    let inputs = [
        "x^3 + 2*x",
        "sin(x) + cos(x)",
        "x^2 + sin(x)",
        "sin(x) * cos(x)",
        "(x + 1)^3",
    ];

    for input in &inputs {
        println!("================================");
        println!("Input: {input}");

        let mut parser = Parser::new(input, &arena);
        let expr = parser.parse();

        println!("Parsed AST: {expr:?}");

        let deriv = expr.diff(&arena, "x");
        println!("Derivative: {deriv:?}");
    }
}
