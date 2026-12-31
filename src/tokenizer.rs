use crate::prefix_map::{HashPrefixMap, PrefixMap};
use std::collections::VecDeque;
use std::iter::FusedIterator;
use std::sync::LazyLock;
use unicode_segmentation::{GraphemeCursor, UnicodeSegmentation};

/// A parsed token label
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Token {
    /// A token indicating a fraction that has the lowest precedence `/`
    Frac,
    /// A token indicating a superscript `^`
    Super,
    /// A token indicating a subscript `_`
    Sub,
    /// A token indicating the separation of rows and cols in matrices `,`
    Sep,
    /// A number
    Number,
    /// Quoted text
    Text,
    /// A raw identifier
    Ident,
    /// Unmatched characters with no letters or digits, like `?`
    Operator,
    /// A defined symbol token, with the class that says how it spaces
    Symbol(SymbolClass),
    /// A token that can be a binary operator or a prefix sign, like `-`
    ///
    /// Whether it joins the operands around it or binds the one after it is settled while
    /// parsing, giving a [`Sign`][crate::tree::Simple::Sign] or a
    /// [`Signed`][crate::tree::Simple::Signed] operand.
    Sign,
    /// A function
    Function,
    /// A unary operation
    Unary,
    /// A binary operation
    Binary,
    /// An opening bracket
    OpenBracket,
    /// A closing bracket
    CloseBracket,
    /// A bracket that can either open or close
    OpenCloseBracket,
    /// A run of whitespace between other tokens
    ///
    /// The whitespace between `text` or `mbox` and its bracket isn't yielded. Space that was
    /// typed as a symbol, like `quad`, is a [`Symbol`][Token::Symbol] with the
    /// [`Space`][SymbolClass::Space] class instead.
    Space,
}

/// What a defined symbol is, which is what decides the space around it
///
/// Rendering a symbol takes more than its spelling: whether writing it against its neighbor would
/// read as something else, and whether it wants an operand. The class answers both, so that
/// nothing has to be looked up by spelling again.
///
/// The class each symbol in [`ASCIIMATH_TOKENS`] carries is the one asciimath gives it: an
/// operation or a relation symbol is [`Joining`][SymbolClass::Joining], since a text renderer
/// spaces the two alike; a standard function or an operator that takes limits is
/// [`Leading`][SymbolClass::Leading]; and anything else is a [`Glyph`][SymbolClass::Glyph], or a
/// [`Name`][SymbolClass::Name] when it is written as letters. Where asciimath lists a symbol only
/// among its miscellaneous ones, which says nothing about how it spaces, LaTeX's class settles
/// it, which is how `:.`, `:'`, `diamond`, `frown`, `int` and `oint` get theirs. Negation and the
/// quantifiers are the exception to both: they are plain symbols that still want the operand
/// after them.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SymbolClass {
    /// A symbol written as its own glyph, like `alpha`
    Glyph,
    /// A symbol written as a run of letters, like `dx`
    Name,
    /// An operator joining the operands on either side of it, like `=` or `xx`
    Joining,
    /// A joining operator written as a run of letters, like `mod`
    JoiningName,
    /// An operator wanting the operand after it, like `sum`
    Leading,
    /// A leading operator written as a run of letters, like `lim`
    LeadingName,
    /// Space written as a symbol, like `quad`
    ///
    /// Whitespace that was typed is a [`Token::Space`] instead.
    Space,
    /// The separator between matrix cells and tuple elements, `,`
    ///
    /// The default tokens spell it [`Token::Sep`], which the parse gives this class.
    Separator,
}

impl SymbolClass {
    /// Whether the symbol is written as a run of letters rather than its own glyph
    ///
    /// Two of these written against each other read as one name, as `dx` and `dy` would, so they
    /// always need a space between them.
    #[must_use]
    pub const fn is_name(self) -> bool {
        matches!(
            self,
            SymbolClass::Name | SymbolClass::JoiningName | SymbolClass::LeadingName
        )
    }

    /// Whether the symbol joins the operands on either side of it
    #[must_use]
    pub const fn joins_operands(self) -> bool {
        matches!(self, SymbolClass::Joining | SymbolClass::JoiningName)
    }

    /// Whether the symbol wants the operand after it
    #[must_use]
    pub const fn takes_operand(self) -> bool {
        matches!(self, SymbolClass::Leading | SymbolClass::LeadingName)
    }
}

/// A spelling of a token, with the unicode form asciimath renders it as
///
/// `unicode` is [`None`] when the spelling renders as typed, like `=` or `(`, or has no form of its
/// own, like `sin`, `sqrt` or `dx`. An invisible bracket, like `{:`, renders as `Some("")`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct TokenSpelling {
    /// The spelling as typed
    pub spelling: &'static str,
    /// The token the spelling is
    pub token: Token,
    /// The unicode form it renders as, if different from the spelling
    pub unicode: Option<&'static str>,
}

impl TokenSpelling {
    /// The spelling and its token, as a token map takes them
    #[must_use]
    pub const fn entry(self) -> (&'static str, Token) {
        (self.spelling, self.token)
    }
}

macro_rules! tokens {
    ($($token:expr => $($spelling:literal $(=> $unicode:literal)?),+;)+) => {
        [
            $(
                $(
                    TokenSpelling {
                        spelling: $spelling,
                        token: $token,
                        unicode: tokens!(@unicode $($unicode)?),
                    },
                )+
            )+
        ]
    };
    (@unicode) => {
        None
    };
    (@unicode $unicode:literal) => {
        Some($unicode)
    };
}

/// The tokens for standard asciimath, each with the unicode form it renders as
///
/// This is exported to enable easily alternate parsing, verification of string slices,
/// or rendering. The forms follow asciimath's own. The default tokenizer also accepts each form as
/// a spelling of the same token; see [`asciimath_spellings`].
pub static ASCIIMATH_TOKENS: [TokenSpelling; 431] = {
    use SymbolClass::{Glyph, Joining, JoiningName, Leading, LeadingName, Name, Space};
    use Token::{
        Binary, CloseBracket, Frac, Function, OpenBracket, OpenCloseBracket, Sep, Sign, Sub, Super,
        Symbol, Unary,
    };

    tokens!(
        Frac => "/";
        Super => "^";
        Sub => "_";
        Sep => ",";
        // `−` is the true minus sign
        Sign => "+", "-", "−", "+-" => "±", "pm" => "±", "-+" => "∓", "mp" => "∓";
        Function => "sin", "cos", "tan", "sinh", "cosh", "tanh", "cot", "sec", "csc", "arcsin",
            "arccos", "arctan", "coth", "sech", "csch", "exp", "log", "ln", "det", "gcd", "lcm",
            "Sin", "Cos", "Tan", "Arcsin", "Arccos", "Arctan", "Sinh", "Cosh", "Tanh", "Cot",
            "Sec", "Csc", "Log", "Ln", "f", "g", "arcsec", "arccsc", "arccot";
        Unary => "sqrt", "abs", "norm", "floor", "ceil", "Abs", "hat", "bar", "overline", "vec",
            "dot", "ddot", "overarc", "overparen", "ul", "underline", "ubrace", "underbrace",
            "obrace", "overbrace", "text", "mbox", "cancel", "tilde";
        // font commands; italic and the combined fonts aren't asciimath's
        Unary => "bb", "mathbf", "sf", "mathsf", "bbb", "mathbb", "cc", "mathcal", "tt", "mathtt",
            "fr", "mathfrak", "it", "mathit", "bbit", "bbsf", "sfit", "bbsfit", "bbcc", "bbfr";
        Binary => "frac", "root", "stackrel", "overset", "underset", "color", "id", "class";
        // greek symbols; `ϵ` is the lunate epsilon, which no asciimath name renders as
        Symbol(Glyph) => "alpha" => "α", "Alpha" => "Α", "beta" => "β", "Beta" => "Β",
            "chi" => "χ", "Chi" => "Χ", "delta" => "δ", "Delta" => "Δ", "epsi" => "ε",
            "Epsi" => "Ε", "epsilon" => "ε", "Epsilon" => "Ε", "varepsilon" => "ɛ", "eta" => "η",
            "Eta" => "Η", "gamma" => "γ", "Gamma" => "Γ", "iota" => "ι", "Iota" => "Ι",
            "kappa" => "κ", "Kappa" => "Κ", "varkappa" => "ϰ", "lambda" => "λ", "Lambda" => "Λ",
            "lamda" => "λ", "Lamda" => "Λ", "mu" => "μ", "Mu" => "Μ", "nu" => "ν", "Nu" => "Ν",
            "omega" => "ω", "Omega" => "Ω", "phi" => "ϕ", "varphi" => "φ", "Phi" => "Φ",
            "pi" => "π", "Pi" => "Π", "varpi" => "ϖ", "psi" => "ψ", "Psi" => "Ψ", "rho" => "ρ",
            "Rho" => "Ρ", "varrho" => "ϱ", "sigma" => "σ", "Sigma" => "Σ", "tau" => "τ",
            "Tau" => "Τ", "theta" => "θ", "vartheta" => "ϑ", "Theta" => "Θ", "Vartheta" => "ϴ",
            "upsilon" => "υ", "Upsilon" => "Υ", "xi" => "ξ", "Xi" => "Ξ", "zeta" => "ζ",
            "Zeta" => "Ζ", "ϵ";
        // operations
        // `//` is division drawn with a slash, and `\\` the set difference drawn with a backslash
        Symbol(Joining) => "*" => "⋅", "cdot" => "⋅", "**" => "∗", "ast" => "∗", "***" => "⋆",
            "star" => "⋆", "//" => "/", "\\\\" => "\\", "backslash" => "\\", "setminus" => "\\",
            "xx" => "×", "times" => "×", "|><" => "⋉", "ltimes" => "⋉", "><|" => "⋊",
            "rtimes" => "⋊", "|><|" => "⋈", "bowtie" => "⋈", "-:" => "÷", "div" => "÷",
            "divide" => "÷", "@" => "∘", "circ" => "∘", "o+" => "⊕", "oplus" => "⊕", "ox" => "⊗",
            "otimes" => "⊗", "o." => "⊙", "odot" => "⊙", "^^" => "∧", "wedge" => "∧", "land" => "∧",
            "vv" => "∨", "vee" => "∨", "lor" => "∨", "nn" => "∩", "cap" => "∩", "uu" => "∪",
            "cup" => "∪", "o-" => "⊖", "ominus" => "⊖", "oslash" => "⊘";
        // asciimath lists the daggers among its operations, but each is a mark after an operand
        Symbol(Glyph) => "dag" => "†", "dagger" => "†", "ddag" => "‡", "ddagger" => "‡";
        // big operations, which want the operand after them
        Symbol(Leading) => "sum" => "∑", "prod" => "∏", "^^^" => "⋀", "bigwedge" => "⋀",
            "vvv" => "⋁", "bigvee" => "⋁", "nnn" => "⋂", "bigcap" => "⋂", "uuu" => "⋃",
            "bigcup" => "⋃";
        // relations
        Symbol(Joining) => "=", "!=" => "≠", "ne" => "≠", ":=", "<", "lt" => "<", "<=" => "≤",
            "le" => "≤", "lt=" => "≤", "leq" => "≤", ">", "gt" => ">", "mlt" => "≪", "ll" => "≪",
            ">=" => "≥", "ge" => "≥", "gt=" => "≥", "geq" => "≥", "mgt" => "≫", "gg" => "≫",
            "-<" => "≺", "prec" => "≺", "-lt" => "≺", ">-" => "≻", "succ" => "≻", "-<=" => "⪯",
            "preceq" => "⪯", ">-=" => "⪰", "succeq" => "⪰", "in" => "∈", "!in" => "∉",
            "notin" => "∉", "sub" => "⊂", "subset" => "⊂", "sup" => "⊃", "supset" => "⊃",
            "sube" => "⊆", "subseteq" => "⊆", "supe" => "⊇", "supseteq" => "⊇", "!sub" => "⊄",
            "nsub" => "⊄", "notsubset" => "⊄", "!sube" => "⊈", "nsubseteq" => "⊈",
            "notsubseteq" => "⊈", "!sup" => "⊅", "nsup" => "⊅", "notsupset" => "⊅", "!supe" => "⊉",
            "nsupseteq" => "⊉", "notsupseteq" => "⊉", "-=" => "≡", "equiv" => "≡", "!-=" => "≢",
            "notequiv" => "≢", "~=" => "≅", "cong" => "≅", "~~" => "≈", "approx" => "≈", "~" => "∼",
            "sim" => "∼", "prop" => "∝", "propto" => "∝";
        // logical
        Symbol(JoiningName) => "and", "or", "if";
        // negation and the quantifiers, plain glyphs that still want the operand after them
        Symbol(Leading) => "not" => "¬", "neg" => "¬", "AA" => "∀", "forall" => "∀", "EE" => "∃",
            "exists" => "∃", "!EE" => "∄", "notexists" => "∄";
        Symbol(Joining) => "=>" => "⇒", "implies" => "⇒", "<=>" => "⇔", "iff" => "⇔",
            "|--" => "⊢", "vdash" => "⊢", "|==" => "⊨", "models" => "⊨";
        Symbol(Glyph) => "_|_" => "⊥", "bot" => "⊥", "TT" => "⊤", "top" => "⊤";
        // misc; asciimath lists these only among its miscellaneous symbols, so LaTeX settles them
        Symbol(Joining) => ":|:" => "|", ":." => "∴", "therefore" => "∴", ":'" => "∵",
            "because" => "∵", "diamond" => "⋄", "frown" => "⌢";
        Symbol(Leading) => "int" => "∫", "oint" => "∮", "iint" => "∬", "iiint" => "∭",
            "oiint" => "∯", "oiiint" => "∰";
        Symbol(Space) => "\\ " => " ", "quad" => "\u{2003}", "qquad" => "\u{2003}\u{2003}",
            "enspace" => "\u{2002}", "thinspace" => "\u{2009}";
        Symbol(Glyph) => "del" => "∂", "partial" => "∂", "grad" => "∇", "nabla" => "∇",
            "O/" => "∅", "emptyset" => "∅", "oo" => "∞", "infty" => "∞", "aleph" => "ℵ",
            "...", "…", "ldots" => "...", "/_" => "∠", "angle" => "∠", "/_\\" => "△",
            "triangle" => "△", "'" => "′", "prime" => "′", "cdots" => "⋯", "vdots" => "⋮",
            "ddots" => "⋱", "square" => "□", "CC" => "ℂ", "NN" => "ℕ", "QQ" => "ℚ", "RR" => "ℝ",
            "ZZ" => "ℤ", "ell" => "ℓ", "hbar" => "ℏ";
        // not asciimath symbols, but each completes the operand before it, so a sign after joins
        Symbol(Glyph) => "!", "%";
        // underover
        Symbol(LeadingName) => "lim", "Lim", "dim", "lub", "glb", "min", "max";
        Symbol(JoiningName) => "mod";
        // arrows
        Symbol(Joining) => "uarr" => "↑", "uparrow" => "↑", "uArr" => "⇑", "Uparrow" => "⇑",
            "darr" => "↓", "downarrow" => "↓", "rarr" => "→", "rightarrow" => "→", "->" => "→",
            "to" => "→", ">->" => "↣", "rightarrowtail" => "↣", "->>" => "↠",
            "twoheadrightarrow" => "↠", ">->>" => "⤖", "twoheadrightarrowtail" => "⤖", "|->" => "↦",
            "mapsto" => "↦", "larr" => "←", "leftarrow" => "←", "<-" => "←", "harr" => "↔",
            "leftrightarrow" => "↔", "<->" => "↔", "rArr" => "⇒", "Rightarrow" => "⇒", "==>" => "⇒",
            "lArr" => "⇐", "Leftarrow" => "⇐", "<==" => "⇐", "hArr" => "⇔", "Leftrightarrow" => "⇔",
            "<==>" => "⇔", "dArr" => "⇓", "Downarrow" => "⇓", "rightleftharpoons" => "⇌";
        // brackets; the floor and ceiling marks are brackets here, where asciimath makes them
        // plain symbols
        OpenBracket => "(", "[", "{", "|:" => "|", "(:" => "⟨", "<<" => "⟨", "langle" => "⟨",
            "left(" => "(", "left[" => "[", "{:" => "", "|__" => "⌊", "lfloor" => "⌊",
            "|~" => "⌈", "lceiling" => "⌈";
        CloseBracket => ")", "]", "}", ":|" => "|", ":)" => "⟩", ">>" => "⟩", "rangle" => "⟩",
            "right)" => ")", "right]" => "]", ":}" => "", "__|" => "⌋", "rfloor" => "⌋",
            "~|" => "⌉", "rceiling" => "⌉";
        OpenCloseBracket => "|", "||";
        // defined names
        Symbol(Name) => "dx", "dy", "dz", "dt";
    )
};

/// Whether `form` is another spelling of its own token in the default token map
///
/// A form isn't when it is empty, whitespace, which is always [`Token::Space`], already a spelling
/// in [`ASCIIMATH_TOKENS`], or the form of an earlier entry.
fn is_new_spelling(index: usize, form: &str) -> bool {
    !form.trim_start().is_empty()
        && ASCIIMATH_TOKENS.iter().all(|entry| entry.spelling != form)
        && ASCIIMATH_TOKENS[..index]
            .iter()
            .all(|entry| entry.unicode != Some(form))
}

/// Every spelling the default tokenizer accepts, with its token
///
/// These are the spellings in [`ASCIIMATH_TOKENS`] followed by each unicode form that isn't
/// already one of them, so typed `⊂` is the same token as `subset`. The forms left out are the
/// ones that are already the spelling of something else: `/` (from `//`) stays a fraction, `|`
/// (from `|:`, `:|` and `:|:`) stays a bracket that can open or close, `<` and `>` (from `lt` and
/// `gt`) and `(`, `[`, `)` and `]` (from `left(` and friends) are their own spellings already; and
/// the empty forms of `{:` and `:}` and the spaces of `\ `, `quad`, `qquad`, `enspace` and
/// `thinspace`, since typed whitespace is always [`Token::Space`].
///
/// # Example
/// ```
/// use asciimath_parser::prefix_map::HashPrefixMap;
/// use asciimath_parser::{asciimath_spellings, Tokenizer};
///
/// let token_map = HashPrefixMap::from_iter(asciimath_spellings());
/// let tokens = Tokenizer::with_tokens("a ⊂ b", &token_map, true);
/// ```
pub fn asciimath_spellings() -> impl Iterator<Item = (&'static str, Token)> + Clone {
    let forms = ASCIIMATH_TOKENS
        .iter()
        .enumerate()
        .filter_map(|(index, entry)| {
            entry
                .unicode
                .filter(|form| is_new_spelling(index, form))
                .map(|form| (form, entry.token))
        });
    ASCIIMATH_TOKENS
        .iter()
        .map(|entry| entry.entry())
        .chain(forms)
}

pub type DefaultTokens = HashPrefixMap<&'static str, Token>;

static DEFAULT_TOKENS: LazyLock<DefaultTokens> =
    LazyLock::new(|| HashPrefixMap::from_iter(asciimath_spellings()));

// TODO allow for negative sign preceeding numbers?
fn strip_number(inp: &str) -> Option<(&str, &str)> {
    let mut seen_decimal = false;
    let len = inp
        .bytes()
        .position(|byte| match byte {
            b'.' if !seen_decimal => {
                seen_decimal = true;
                false
            }
            b'0'..=b'9' => false,
            _ => true,
        })
        .unwrap_or(inp.len());
    // a mark on the last digit makes that digit part of the grapheme after the number
    let (number, rest) = inp.split_at(floor_grapheme_boundary(inp, len));
    if number.is_empty() || number == "." {
        None
    } else {
        Some((number, rest))
    }
}

// TODO Add escape behind a tokenizer option
fn strip_text(inp: &str) -> Option<(&str, &str)> {
    if inp.chars().next()? != '"' {
        return None;
    }
    let (len, _) = inp[1..]
        .grapheme_indices(true)
        .find(|&(_, grapheme)| grapheme == "\"")?;
    // NOTE off by 1 because we skipped the first byte
    Some((&inp[1..=len], &inp[len + 2..]))
}

/// The last grapheme boundary at or before byte `len`
fn floor_grapheme_boundary(inp: &str, len: usize) -> usize {
    let bytes = inp.as_bytes();
    match (len.checked_sub(1).map(|last| bytes[last]), bytes.get(len)) {
        (None, _) | (_, None) => len,
        // two ascii characters are two graphemes, except a carriage return and line feed
        (Some(b'\r'), Some(b'\n')) => len - 1,
        (Some(last), Some(&next)) if last.is_ascii() && next.is_ascii() => len,
        _ => {
            // Check the candidate directly so successive lookups don't rescan the prefix.
            let mut cursor = GraphemeCursor::new(len, inp.len(), true);
            if cursor.is_boundary(inp, 0) == Ok(true) {
                len
            } else {
                cursor.prev_boundary(inp, 0).ok().flatten().unwrap_or(0)
            }
        }
    }
}

/// The longest nonempty token that ends between graphemes
fn token_prefix(mut inp: &str, tokens: &impl PrefixMap<Token>) -> Option<(usize, Token)> {
    loop {
        let (len, &token) = tokens.get_longest_prefix(inp)?;
        let end = floor_grapheme_boundary(inp, len);
        if end == 0 {
            return None;
        }
        if end == len {
            return Some((len, token));
        }
        // The match split a grapheme. Try again without that whole grapheme.
        inp = &inp[..end];
    }
}

/// The grapheme at the start of `inp`, if it isn't empty
fn first_grapheme(inp: &str) -> Option<&str> {
    match inp.as_bytes() {
        [] => None,
        [first, ..] if first.is_ascii() && floor_grapheme_boundary(inp, 1) == 1 => Some(&inp[..1]),
        _ => inp.graphemes(true).next(),
    }
}

/// The token for characters that didn't match any token, number, or text
fn unmatched_token(raw: &str) -> Token {
    if raw.chars().any(char::is_alphanumeric) {
        Token::Ident
    } else {
        Token::Operator
    }
}

/// Unary tokens whose bracketed argument is literal text rather than math.
const TEXT_COMMANDS: [&str; 2] = ["text", "mbox"];

/// A tokenizer where unknown characters are parsed as individual identifiers
///
/// This is the compliant mode of tokenization for for asciimath and means that unknown characters
/// are identified individually. As in asciimath, unknown characters that aren't letters or digits,
/// like `?`, are [operators][Token::Operator] instead.
///
/// A character here is a grapheme, what a reader sees as one character, so a letter with
/// combining marks, like `x̂` typed as `x` and a combining hat, is one identifier, and no token
/// or number ends partway through one.
///
/// As in asciimath, when a `text` or `mbox` [unary][Token::Unary] token is followed by `(`, `[`,
/// or `{`, everything up to the first matching close bracket is a single [`Token::Text`], so
/// `text(a b)` yields `text`, `(`, `a b`, `)`. Without a close bracket the text runs to the end
/// of the input.
///
/// # Example
/// ```
/// use asciimath_parser::{Tokenizer, Token};
/// let res: Vec<_> = Tokenizer::new("ab").collect();
/// assert_eq!(res, [("a", Token::Ident), ("b", Token::Ident)]);
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Tokenizer<'a, 'b, T> {
    remaining: &'a str,
    token_map: &'b T,
    char_ident: bool,
    /// Tokens already split off `remaining`, emitted before tokenizing it further.
    queued: VecDeque<(&'a str, Token)>,
}

impl<'a> Tokenizer<'a, 'static, DefaultTokens> {
    /// Create a new tokenizer with the default tokens.
    ///
    /// Ignoring performance differences, this achieves the same result as:
    /// ```
    /// use asciimath_parser::prefix_map::HashPrefixMap;
    /// use asciimath_parser::{Tokenizer, asciimath_spellings};
    ///
    /// Tokenizer::with_tokens("...", &HashPrefixMap::from_iter(asciimath_spellings()), true);
    /// ```
    #[must_use]
    pub fn new(inp: &'a str) -> Self {
        Self::with_tokens(inp, &DEFAULT_TOKENS, true)
    }
}

impl<'a, 'b, T> Tokenizer<'a, 'b, T> {
    /// Create a new tokenizer with custom tokens
    ///
    /// # Parameters
    /// - `inp`: the string to tokenize
    /// - `token_map`: a prefix map of available tokens
    /// - `char_ident`: whether to parse individual graphemes as identifiers (standard) or to
    ///   treat entire sequences of unmatched characters as a single identifier. Either way, a token
    ///   with no letters or digits is an [operator][Token::Operator].
    pub fn with_tokens(inp: &'a str, token_map: &'b T, char_ident: bool) -> Self {
        Tokenizer {
            remaining: inp,
            token_map,
            char_ident,
            queued: VecDeque::new(),
        }
    }

    /// Queue a bracketed literal text argument at the start of `remaining`, if there is one.
    fn queue_literal_text(&mut self) {
        let rest = self.remaining.trim_start();
        let close = match rest.chars().next() {
            Some('(') => ')',
            Some('[') => ']',
            Some('{') => '}',
            _ => return,
        };
        if floor_grapheme_boundary(rest, 1) != 1 {
            return;
        }
        let (open, after_open) = rest.split_at(1);
        self.queued.push_back((open, Token::OpenBracket));
        if let Some((len, _)) = after_open.match_indices(close).find(|&(i, _)| {
            // A prepend can join from the left and a combining mark from the right.
            floor_grapheme_boundary(after_open, i) == i
                && floor_grapheme_boundary(after_open, i + 1) == i + 1
        }) {
            let (text, after_text) = after_open.split_at(len);
            let (close, remaining) = after_text.split_at(1);
            self.queued.push_back((text, Token::Text));
            self.queued.push_back((close, Token::CloseBracket));
            self.remaining = remaining;
        } else {
            let (text, remaining) = after_open.split_at(after_open.len());
            self.queued.push_back((text, Token::Text));
            self.remaining = remaining;
        }
    }
}

impl<'a, T> Iterator for Tokenizer<'a, '_, T>
where
    T: PrefixMap<Token>,
{
    type Item = (&'a str, Token);

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(queued) = self.queued.pop_front() {
            return Some(queued);
        }
        let trimmed = self.remaining.trim_start();
        let (space, rest) = self
            .remaining
            .split_at(self.remaining.len() - trimmed.len());
        if !space.is_empty() {
            self.remaining = rest;
            Some((space, Token::Space))
        } else if let Some((len, token)) = token_prefix(self.remaining, self.token_map) {
            let (pref, rem) = self.remaining.split_at(len);
            self.remaining = rem;
            if token == Token::Unary && TEXT_COMMANDS.contains(&pref) {
                self.queue_literal_text();
            }
            Some((pref, token))
        } else if let Some((num, res)) = strip_number(self.remaining) {
            // number
            self.remaining = res;
            Some((num, Token::Number))
        } else if let Some((text, res)) = strip_text(self.remaining) {
            // text
            self.remaining = res;
            Some((text, Token::Text))
        } else if self.char_ident {
            first_grapheme(self.remaining).map(|raw| {
                self.remaining = &self.remaining[raw.len()..];
                (raw, unmatched_token(raw))
            })
        } else {
            // one ident per run of unmatched chars; only break where a token/number/text starts, so
            // a non-decimal '.' or unclosed '"' stays in the run rather than ending it
            let len = self
                .remaining
                .grapheme_indices(true)
                .skip(1)
                .find(|&(index, _)| {
                    let rest = &self.remaining[index..];
                    rest.starts_with(char::is_whitespace)
                        || strip_number(rest).is_some()
                        || strip_text(rest).is_some()
                        || token_prefix(rest, self.token_map).is_some()
                })
                .map_or(self.remaining.len(), |(i, _)| i);
            // len == 0 only at end of input, since nothing matches at the current position
            if len == 0 {
                None
            } else {
                let raw = &self.remaining[..len];
                self.remaining = &self.remaining[len..];
                Some((raw, unmatched_token(raw)))
            }
        }
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let queued = self.queued.len();
        (queued, Some(queued + self.remaining.len()))
    }
}

impl<T> FusedIterator for Tokenizer<'_, '_, T> where T: PrefixMap<Token> {}

#[cfg(test)]
mod tests {
    use crate::prefix_map::HashPrefixMap;
    use crate::{
        ASCIIMATH_TOKENS, SymbolClass, Token, TokenSpelling, Tokenizer, asciimath_spellings,
    };

    fn not_space(&(_, token): &(&str, Token)) -> bool {
        token != Token::Space
    }

    #[test]
    fn whitespace_is_a_token() {
        let tokens: Vec<_> = Tokenizer::new(" a  +\tb ").collect();
        assert_eq!(
            *tokens,
            [
                (" ", Token::Space),
                ("a", Token::Ident),
                ("  ", Token::Space),
                ("+", Token::Sign),
                ("\t", Token::Space),
                ("b", Token::Ident),
                (" ", Token::Space),
            ]
        );
    }

    #[test]
    fn decimal_numbers() {
        let tokens: Vec<_> = Tokenizer::new("3.14 .5 1.2.3").filter(not_space).collect();
        assert_eq!(
            *tokens,
            [
                ("3.14", Token::Number),
                (".5", Token::Number),
                ("1.2", Token::Number),
                (".3", Token::Number),
            ]
        );
    }

    #[test]
    fn unknown_non_letters_are_operators() {
        let tokens: Vec<_> = Tokenizer::new("a+b?é").filter(not_space).collect();
        assert_eq!(
            *tokens,
            [
                ("a", Token::Ident),
                ("+", Token::Sign),
                ("b", Token::Ident),
                ("?", Token::Operator),
                ("é", Token::Ident),
            ]
        );

        let token_map = HashPrefixMap::from_iter(asciimath_spellings());
        let runs: Vec<_> = Tokenizer::with_tokens("ab ?; c", &token_map, false)
            .filter(not_space)
            .collect();
        assert_eq!(
            *runs,
            [
                ("ab", Token::Ident),
                ("?;", Token::Operator),
                ("c", Token::Ident),
            ]
        );
    }

    #[test]
    fn unterminated_text() {
        // an opening quote with no closing quote isn't text; the quote falls through to an operator
        let tokens: Vec<_> = Tokenizer::new(r#""ab"#).filter(not_space).collect();
        assert_eq!(
            *tokens,
            [
                ("\"", Token::Operator),
                ("a", Token::Ident),
                ("b", Token::Ident)
            ]
        );
    }

    #[test]
    fn char_tokenizer() {
        let tokens: Vec<_> = Tokenizer::new(r#"frac (abs x) xy / 7^2 "text with spaces""#)
            .filter(not_space)
            .collect();
        assert_eq!(
            *tokens,
            [
                ("frac", Token::Binary),
                ("(", Token::OpenBracket),
                ("abs", Token::Unary),
                ("x", Token::Ident),
                (")", Token::CloseBracket),
                ("x", Token::Ident),
                ("y", Token::Ident),
                ("/", Token::Frac),
                ("7", Token::Number),
                ("^", Token::Super),
                ("2", Token::Number),
                ("text with spaces", Token::Text),
            ]
        );
    }

    #[test]
    fn str_tokenizer() {
        let token_map = HashPrefixMap::from_iter(asciimath_spellings());
        let tokens: Vec<_> = Tokenizer::with_tokens(
            r#"frac (abs x) xy / 7^2 "text with spaces""#,
            &token_map,
            false,
        )
        .filter(not_space)
        .collect();
        assert_eq!(
            *tokens,
            [
                ("frac", Token::Binary),
                ("(", Token::OpenBracket),
                ("abs", Token::Unary),
                ("x", Token::Ident),
                (")", Token::CloseBracket),
                ("xy", Token::Ident),
                ("/", Token::Frac),
                ("7", Token::Number),
                ("^", Token::Super),
                ("2", Token::Number),
                ("text with spaces", Token::Text),
            ]
        );
    }

    #[test]
    fn a_grapheme_is_one_character() {
        let tokens: Vec<_> = Tokenizer::new("x\u{302} + e\u{301} =\u{338} 12\u{302} 🇺🇸 \u{600}1")
            .filter(not_space)
            .collect();
        assert_eq!(
            *tokens,
            [
                ("x\u{302}", Token::Ident),
                ("+", Token::Sign),
                ("e\u{301}", Token::Ident),
                ("=\u{338}", Token::Operator),
                ("1", Token::Number),
                ("2\u{302}", Token::Ident),
                ("🇺🇸", Token::Operator),
                ("\u{600}1", Token::Ident),
            ]
        );

        let token_map = HashPrefixMap::from_iter(asciimath_spellings());
        let runs: Vec<_> = Tokenizer::with_tokens("ab\u{302}+c a=\u{338}b", &token_map, false)
            .filter(not_space)
            .collect();
        assert_eq!(
            *runs,
            [
                ("ab\u{302}", Token::Ident),
                ("+", Token::Sign),
                ("c", Token::Ident),
                ("a=\u{338}b", Token::Ident),
            ]
        );
    }

    #[test]
    fn longest_token_ending_on_a_grapheme_boundary() {
        let tokens: Vec<_> = Tokenizer::new("sinh sinh\u{302}")
            .filter(not_space)
            .collect();
        assert_eq!(
            *tokens,
            [
                ("sinh", Token::Function),
                ("sin", Token::Function),
                ("h\u{302}", Token::Ident),
            ]
        );
    }

    #[test]
    fn identifier_run_stops_before_a_token_at_a_grapheme_boundary() {
        let token_map = HashPrefixMap::from_iter(asciimath_spellings());
        let tokens: Vec<_> = Tokenizer::with_tokens("xycosh\u{302}", &token_map, false).collect();
        assert_eq!(
            *tokens,
            [
                ("xy", Token::Ident),
                ("cos", Token::Function),
                ("h\u{302}", Token::Ident),
            ]
        );
    }

    #[test]
    fn str_tokenizer_absorbs_stray_dot_and_unterminated_text() {
        let token_map = HashPrefixMap::from_iter(asciimath_spellings());

        let dotted: Vec<_> = Tokenizer::with_tokens("a.b + c", &token_map, false)
            .filter(not_space)
            .collect();
        assert_eq!(
            *dotted,
            [
                ("a.b", Token::Ident),
                ("+", Token::Sign),
                ("c", Token::Ident),
            ]
        );

        let unterm: Vec<_> = Tokenizer::with_tokens(r#"x "unterm"#, &token_map, false)
            .filter(not_space)
            .collect();
        assert_eq!(*unterm, [("x", Token::Ident), ("\"unterm", Token::Ident)]);
    }

    #[test]
    fn signs_have_their_own_class() {
        let tokens: Vec<_> = Tokenizer::new("+ - +- pm -+ mp -= o- -> ?")
            .filter(not_space)
            .collect();
        assert_eq!(
            *tokens,
            [
                ("+", Token::Sign),
                ("-", Token::Sign),
                ("+-", Token::Sign),
                ("pm", Token::Sign),
                ("-+", Token::Sign),
                ("mp", Token::Sign),
                ("-=", Token::Symbol(SymbolClass::Joining)),
                ("o-", Token::Symbol(SymbolClass::Joining)),
                ("->", Token::Symbol(SymbolClass::Joining)),
                ("?", Token::Operator),
            ]
        );
    }

    #[test]
    fn symbols_carry_a_class() {
        let tokens: Vec<_> = Tokenizer::new("alpha dx = mod sum lim quad , \\ ")
            .filter(not_space)
            .collect();
        assert_eq!(
            *tokens,
            [
                ("alpha", Token::Symbol(SymbolClass::Glyph)),
                ("dx", Token::Symbol(SymbolClass::Name)),
                ("=", Token::Symbol(SymbolClass::Joining)),
                ("mod", Token::Symbol(SymbolClass::JoiningName)),
                ("sum", Token::Symbol(SymbolClass::Leading)),
                ("lim", Token::Symbol(SymbolClass::LeadingName)),
                ("quad", Token::Symbol(SymbolClass::Space)),
                (",", Token::Sep),
                ("\\ ", Token::Symbol(SymbolClass::Space)),
            ]
        );
    }

    #[test]
    fn the_slashes_are_operations() {
        let tokens: Vec<_> = Tokenizer::new("// \\\\ backslash setminus")
            .filter(not_space)
            .collect();
        assert_eq!(
            *tokens,
            [
                ("//", Token::Symbol(SymbolClass::Joining)),
                ("\\\\", Token::Symbol(SymbolClass::Joining)),
                ("backslash", Token::Symbol(SymbolClass::Joining)),
                ("setminus", Token::Symbol(SymbolClass::Joining)),
            ]
        );
    }

    #[test]
    fn the_daggers_are_plain_symbols() {
        let tokens: Vec<_> = Tokenizer::new("dag dagger ddag ddagger")
            .filter(not_space)
            .collect();
        assert_eq!(
            *tokens,
            [
                ("dag", Token::Symbol(SymbolClass::Glyph)),
                ("dagger", Token::Symbol(SymbolClass::Glyph)),
                ("ddag", Token::Symbol(SymbolClass::Glyph)),
                ("ddagger", Token::Symbol(SymbolClass::Glyph)),
            ]
        );
    }

    #[test]
    fn the_floor_and_ceiling_marks_are_brackets() {
        let tokens: Vec<_> = Tokenizer::new("|__ lfloor |~ lceiling __| rfloor ~| rceiling")
            .filter(not_space)
            .collect();
        assert_eq!(
            *tokens,
            [
                ("|__", Token::OpenBracket),
                ("lfloor", Token::OpenBracket),
                ("|~", Token::OpenBracket),
                ("lceiling", Token::OpenBracket),
                ("__|", Token::CloseBracket),
                ("rfloor", Token::CloseBracket),
                ("~|", Token::CloseBracket),
                ("rceiling", Token::CloseBracket),
            ]
        );
    }

    #[test]
    fn a_floor_mark_outruns_the_bar_and_the_subscript_it_starts_with() {
        // "|" is itself a bracket and "_" a subscript, so only the longest match gets these right
        let tokens: Vec<_> = Tokenizer::new("a|__b__|").collect();
        assert_eq!(
            *tokens,
            [
                ("a", Token::Ident),
                ("|__", Token::OpenBracket),
                ("b", Token::Ident),
                ("__|", Token::CloseBracket),
            ]
        );
        let tokens: Vec<_> = Tokenizer::new("x__|").collect();
        assert_eq!(*tokens, [("x", Token::Ident), ("__|", Token::CloseBracket)]);
        // "_|_" is longer still, so it wins over the subscript and the floor mark both
        let tokens: Vec<_> = Tokenizer::new("x_|__").collect();
        assert_eq!(
            *tokens,
            [
                ("x", Token::Ident),
                ("_|_", Token::Symbol(SymbolClass::Glyph)),
                ("_", Token::Sub),
            ]
        );
    }

    #[test]
    fn a_spelling_does_not_decide_its_class() {
        let tokens: Vec<_> = Tokenizer::new("^^ ^^^ nn nnn").filter(not_space).collect();
        assert_eq!(
            *tokens,
            [
                ("^^", Token::Symbol(SymbolClass::Joining)),
                ("^^^", Token::Symbol(SymbolClass::Leading)),
                ("nn", Token::Symbol(SymbolClass::Joining)),
                ("nnn", Token::Symbol(SymbolClass::Leading)),
            ]
        );
    }

    #[test]
    fn classes_say_what_a_symbol_wants() {
        for class in [
            SymbolClass::Name,
            SymbolClass::JoiningName,
            SymbolClass::LeadingName,
        ] {
            assert!(class.is_name(), "{class:?}");
        }
        for class in [
            SymbolClass::Glyph,
            SymbolClass::Joining,
            SymbolClass::Leading,
            SymbolClass::Space,
            SymbolClass::Separator,
        ] {
            assert!(!class.is_name(), "{class:?}");
        }
        for class in [SymbolClass::Joining, SymbolClass::JoiningName] {
            assert!(
                class.joins_operands() && !class.takes_operand(),
                "{class:?}"
            );
        }
        for class in [SymbolClass::Leading, SymbolClass::LeadingName] {
            assert!(
                class.takes_operand() && !class.joins_operands(),
                "{class:?}"
            );
        }
        for class in [
            SymbolClass::Glyph,
            SymbolClass::Name,
            SymbolClass::Space,
            SymbolClass::Separator,
        ] {
            assert!(
                !class.joins_operands() && !class.takes_operand(),
                "{class:?}"
            );
        }
    }

    #[test]
    fn asciimath_symbols() {
        let tokens: Vec<_> = Tokenizer::new("x ~~ y !sube o- arcsec bbsfit dArr")
            .filter(not_space)
            .collect();
        assert_eq!(
            *tokens,
            [
                ("x", Token::Ident),
                ("~~", Token::Symbol(SymbolClass::Joining)),
                ("y", Token::Ident),
                ("!sube", Token::Symbol(SymbolClass::Joining)),
                ("o-", Token::Symbol(SymbolClass::Joining)),
                ("arcsec", Token::Function),
                ("bbsfit", Token::Unary),
                ("dArr", Token::Symbol(SymbolClass::Joining)),
            ]
        );
        assert!(
            ASCIIMATH_TOKENS
                .iter()
                .any(|entry| entry.spelling == "approx")
        );
        assert!(
            !ASCIIMATH_TOKENS
                .iter()
                .any(|entry| entry.spelling == "aprox")
        );
    }

    #[test]
    fn similar_forms_are_the_ones_asciimath_uses() {
        for (spelling, unicode) in [
            ("epsilon", "\u{3b5}"),
            ("varepsilon", "\u{25b}"),
            ("phi", "\u{3d5}"),
            ("varphi", "\u{3c6}"),
            ("ldots", "..."),
        ] {
            let entry = ASCIIMATH_TOKENS
                .iter()
                .find(|entry| entry.spelling == spelling);
            assert_eq!(
                entry.and_then(|entry| entry.unicode),
                Some(unicode),
                "{spelling}"
            );
        }
    }

    #[test]
    fn typed_characters_no_name_renders_as_are_symbols() {
        for typed in ["\u{3f5}", "\u{2026}"] {
            let tokens: Vec<_> = Tokenizer::new(typed).collect();
            assert_eq!(*tokens, [(typed, Token::Symbol(SymbolClass::Glyph))]);
            let entry = ASCIIMATH_TOKENS
                .iter()
                .find(|entry| entry.spelling == typed);
            assert_eq!(entry.map(|entry| entry.unicode), Some(None), "{typed}");
        }
    }

    #[test]
    fn every_unicode_form_is_a_spelling_of_its_token() {
        // forms that are already another spelling, or whitespace, which is always space
        let collisions: [(&str, Token); 9] = [
            ("/", Token::Frac),
            ("|", Token::OpenCloseBracket),
            ("<", Token::Symbol(SymbolClass::Joining)),
            (">", Token::Symbol(SymbolClass::Joining)),
            ("(", Token::OpenBracket),
            ("[", Token::OpenBracket),
            (")", Token::CloseBracket),
            ("]", Token::CloseBracket),
            (" ", Token::Space),
        ];
        for TokenSpelling {
            spelling,
            token,
            unicode,
        } in ASCIIMATH_TOKENS
        {
            let Some(form) = unicode else { continue };
            assert_ne!(form, spelling, "{spelling} carries itself as its form");
            let tokens: Vec<_> = Tokenizer::new(form).collect();
            if form.is_empty() {
                assert!(tokens.is_empty(), "{spelling}");
            } else if form.trim().is_empty() {
                assert_eq!(*tokens, [(form, Token::Space)], "{spelling}");
            } else if let Some(&(_, other)) = collisions.iter().find(|&&(raw, _)| raw == form) {
                assert_eq!(*tokens, [(form, other)], "{spelling}");
            } else {
                assert_eq!(*tokens, [(form, token)], "{spelling}");
            }
        }
    }

    #[test]
    fn the_spellings_are_the_table_then_its_new_forms() {
        let spellings: Vec<_> = asciimath_spellings().collect();
        let (table, forms) = spellings.split_at(ASCIIMATH_TOKENS.len());
        assert_eq!(*table, ASCIIMATH_TOKENS.map(TokenSpelling::entry));
        for (index, &(form, _)) in forms.iter().enumerate() {
            assert!(
                !table.iter().any(|&(spelling, _)| spelling == form),
                "{form}"
            );
            assert!(
                !forms[..index].iter().any(|&(other, _)| other == form),
                "{form}"
            );
        }
        assert!(forms.contains(&("⊂", Token::Symbol(SymbolClass::Joining))));
        assert!(!forms.iter().any(|&(form, _)| form == "/"));
    }

    #[test]
    fn spellings_beyond_the_asciimath_reference() {
        let tokens: Vec<_> = Tokenizer::new(
            "Alpha varkappa it land lor oslash nsub nsupseteq !EE notexists iint oiiint ell uArr \
             <- <-> ==> <== <==>",
        )
        .filter(not_space)
        .collect();
        let glyph = Token::Symbol(SymbolClass::Glyph);
        let joining = Token::Symbol(SymbolClass::Joining);
        let leading = Token::Symbol(SymbolClass::Leading);
        assert_eq!(
            *tokens,
            [
                ("Alpha", glyph),
                ("varkappa", glyph),
                ("it", Token::Unary),
                ("land", joining),
                ("lor", joining),
                ("oslash", joining),
                ("nsub", joining),
                ("nsupseteq", joining),
                ("!EE", leading),
                ("notexists", leading),
                ("iint", leading),
                ("oiiint", leading),
                ("ell", glyph),
                ("uArr", joining),
                ("<-", joining),
                ("<->", joining),
                ("==>", joining),
                ("<==", joining),
                ("<==>", joining),
            ]
        );
    }

    #[test]
    fn unicode_signs() {
        let tokens: Vec<_> = Tokenizer::new("± ∓ − ⋅ ⟨ ⌋").filter(not_space).collect();
        assert_eq!(
            *tokens,
            [
                ("±", Token::Sign),
                ("∓", Token::Sign),
                ("−", Token::Sign),
                ("⋅", Token::Symbol(SymbolClass::Joining)),
                ("⟨", Token::OpenBracket),
                ("⌋", Token::CloseBracket),
            ]
        );
    }

    #[test]
    fn literal_text_commands() {
        let tokens: Vec<_> = Tokenizer::new("text(hello world) mbox [a+b] x text{ (c) } d")
            .filter(not_space)
            .collect();
        assert_eq!(
            *tokens,
            [
                ("text", Token::Unary),
                ("(", Token::OpenBracket),
                ("hello world", Token::Text),
                (")", Token::CloseBracket),
                ("mbox", Token::Unary),
                ("[", Token::OpenBracket),
                ("a+b", Token::Text),
                ("]", Token::CloseBracket),
                ("x", Token::Ident),
                ("text", Token::Unary),
                ("{", Token::OpenBracket),
                (" (c) ", Token::Text),
                ("}", Token::CloseBracket),
                ("d", Token::Ident),
            ]
        );
    }

    #[test]
    fn literal_text_requires_a_grapheme_boundary_after_the_open() {
        let tokens = HashPrefixMap::from_iter([("text", Token::Unary), ("text(", Token::Binary)]);
        for single in [true, false] {
            let words: Vec<_> = Tokenizer::with_tokens("text(\u{301}", &tokens, single).collect();
            assert_eq!(
                *words,
                [("text", Token::Unary), ("(\u{301}", Token::Operator)]
            );
        }
    }

    #[test]
    fn literal_text_closes_only_at_a_grapheme_boundary() {
        let tokens = HashPrefixMap::from_iter([("mbox", Token::Unary), ("mbox[x]", Token::Binary)]);
        for single in [true, false] {
            let words: Vec<_> =
                Tokenizer::with_tokens("mbox[x]\u{301}\u{600}]y]", &tokens, single).collect();
            assert_eq!(
                *words,
                [
                    ("mbox", Token::Unary),
                    ("[", Token::OpenBracket),
                    ("x]\u{301}\u{600}]y", Token::Text),
                    ("]", Token::CloseBracket),
                ]
            );
        }
    }

    #[test]
    fn literal_text_edge_cases() {
        let empty: Vec<_> = Tokenizer::new("text()").filter(not_space).collect();
        assert_eq!(
            *empty,
            [
                ("text", Token::Unary),
                ("(", Token::OpenBracket),
                ("", Token::Text),
                (")", Token::CloseBracket),
            ]
        );

        let unclosed: Vec<_> = Tokenizer::new("mbox(a b").filter(not_space).collect();
        assert_eq!(
            *unclosed,
            [
                ("mbox", Token::Unary),
                ("(", Token::OpenBracket),
                ("a b", Token::Text),
            ]
        );

        let unbracketed: Vec<_> = Tokenizer::new("text ab").filter(not_space).collect();
        assert_eq!(
            *unbracketed,
            [
                ("text", Token::Unary),
                ("a", Token::Ident),
                ("b", Token::Ident),
            ]
        );

        let token_map = HashPrefixMap::from_iter(asciimath_spellings());
        let words: Vec<_> = Tokenizer::with_tokens("text(a b)", &token_map, false)
            .filter(not_space)
            .collect();
        assert_eq!(
            *words,
            [
                ("text", Token::Unary),
                ("(", Token::OpenBracket),
                ("a b", Token::Text),
                (")", Token::CloseBracket),
            ]
        );
    }

    #[test]
    fn perverse_tokens() {
        let token_map = HashPrefixMap::from_iter([
            ("", Token::Symbol(SymbolClass::Glyph)),
            (" 4", Token::Symbol(SymbolClass::Glyph)),
        ]);
        let tokens: Vec<_> = Tokenizer::with_tokens(" 4 x 4 6", &token_map, false)
            .filter(not_space)
            .collect();
        assert_eq!(
            *tokens,
            [
                ("4", Token::Number),
                ("x", Token::Ident),
                ("4", Token::Number),
                ("6", Token::Number),
            ]
        );
    }
}
