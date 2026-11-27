#!/usr/bin/env python3
"""Generate the Lean 4 Telegram Bot API bindings from python-telegram-bot.

python-telegram-bot (PTB) keeps a complete, typed model of the Bot API. This
script reads PTB's source code with :mod:`ast` (nothing is imported or
executed) and writes three Lean modules:

* ``Telegram/Types.lean``     - every API object, with JSON encoders/decoders
* ``Telegram/Methods.lean``   - every API method as ``Bot.<methodName>``
* ``Telegram/Constants.lean`` - the string/integer enums from ``telegram.constants``

Usage::

    python codegen/gen.py <path to python-telegram-bot/src/telegram> [<output root>]

The output root defaults to the directory that contains ``codegen/``.
Only the Python standard library is needed.
"""

from __future__ import annotations

import ast
import inspect
import os
import re
import sys
import textwrap
from dataclasses import dataclass, field
from pathlib import Path

# ---------------------------------------------------------------------------
# Configuration: places where PTB differs from the plain Bot API.

# PTB classes that are not Bot API objects (helpers, private bases, decrypted
# passport data, ...).
SKIP_CLASSES = {
    "TelegramObject",
    "Bot",
    "_ChatBase",
    "_BaseMedium",
    "_BaseThumbedMedium",
    "_BaseInputMedia",
    "_CredentialsBase",
    "Credentials",
    "SecureData",
    "SecureValue",
    "DataCredentials",
    "FileCredentials",
    "PersonalDetails",
    "ResidentialAddress",
    "IdDocumentData",
}

# Positional ``__init__`` parameters that PTB adds on top of the API.
PTB_EXTRA_CLASS_PARAMS = {"api_kwargs", "bot", "filename_depr", "media_type"}
PTB_EXTRA_CLASS_PARAMS_BY_CLASS = {
    "PassportFile": {"credentials"},
    "EncryptedPassportElement": {"credentials"},
}

# Constant fields that PTB drops because their value is fixed.
CONSTANT_FIELDS = {
    "ForceReply": [("force_reply", "true")],
    "ReplyKeyboardRemove": [("remove_keyboard", "true")],
    "InaccessibleMessage": [("date", "(0 : Int)")],
}

# Abstract API types whose variants carry no discriminator field.
UNTAGGED_UNIONS = {"InputMessageContent"}

# Discriminator key for abstract types that PTB does not decode itself.
UNION_TAG_KEYS = {
    "InlineQueryResult": "type",
    "InputMedia": "type",
    "InputPaidMedia": "type",
    "InputProfilePhoto": "type",
    "InputStoryContent": "type",
    "PassportElementError": "source",
    "StoryAreaType": "type",
}

# PTB type aliases -> Lean type names.
TYPE_ALIASES = {
    "InputPollMedia": "InputMedia",
    "InputPollOptionMedia": "InputMedia",
    "ReplyMarkup": "ReplyMarkup",
}

# Explicit type overrides: (owner, python parameter name) -> Lean type
# owner is a class name or a Bot method name (snake_case, as in PTB).
TYPE_OVERRIDES = {
    ("EncryptedPassportElement", "data"): "String",
}

# Method parameters that PTB makes optional only because it offers
# convenience alternatives (e.g. ``location=`` instead of latitude/longitude).
REQUIRED_OVERRIDES = {
    "send_location": {"latitude", "longitude"},
    "edit_message_live_location": {"latitude", "longitude"},
    "send_venue": {"latitude", "longitude", "title", "address"},
    "send_contact": {"phone_number", "first_name"},
}

# Bot methods that are not Bot API methods.
SKIP_METHODS = {"initialize", "shutdown", "do_api_request"}

# Top-level file parameters that must be referenced with ``attach://``
# (mirrors ``attach=True`` in PTB's Bot).
ATTACH_PARAMS = {"thumbnail", "cover"}
ATTACH_EXCEPTIONS = {("set_sticker_set_thumbnail", "thumbnail")}

# Parameters for which ``Bot.defaults`` provides a fallback value.
DEFAULTED_BOOL_PARAMS = {
    "disable_notification": "disableNotification",
    "protect_content": "protectContent",
}

API_DOCS = "https://core.telegram.org/bots/api"

LEAN_KEYWORDS = {
    "abbrev", "at", "attribute", "axiom", "break", "by", "calc", "catch", "class",
    "continue", "decreasing_by", "def", "deriving", "do", "elab", "else", "end",
    "example", "export", "extends", "finally", "for", "forall", "from", "fun", "have",
    "if", "import", "in", "include", "inductive", "infix", "infixl", "infixr",
    "initialize", "instance", "let", "local", "macro", "match", "mut", "mutual",
    "namespace", "nofun", "nomatch", "noncomputable", "notation", "omit", "opaque",
    "open", "partial", "postfix", "prefix", "private", "protected", "rec", "repeat",
    "return", "section", "set_option", "show", "structure", "suffices", "syntax",
    "termination_by", "then", "theorem", "this", "try", "type", "universe", "unless",
    "unsafe", "variable", "where", "while", "with", "Type", "Prop", "Sort",
}

# ---------------------------------------------------------------------------
# Small helpers


def camel(snake: str) -> str:
    parts = snake.split("_")
    return parts[0] + "".join(p[:1].upper() + p[1:] for p in parts[1:])


def lower_first(s: str) -> str:
    return s[:1].lower() + s[1:]


def ident(name: str) -> str:
    """Escape a Lean identifier if it collides with a keyword."""
    return f"«{name}»" if name in LEAN_KEYWORDS else name


def paren(t: str) -> str:
    return f"({t})" if " " in t else t


def lean_str(s: str) -> str:
    out = []
    for ch in s:
        if ch == "\\":
            out.append("\\\\")
        elif ch == '"':
            out.append('\\"')
        elif ch == "\n":
            out.append("\\n")
        elif ch == "\t":
            out.append("\\t")
        else:
            out.append(ch)
    return '"' + "".join(out) + '"'


def dotted(node: ast.expr) -> str | None:
    if isinstance(node, ast.Name):
        return node.id
    if isinstance(node, ast.Attribute):
        base = dotted(node.value)
        return None if base is None else f"{base}.{node.attr}"
    return None


# ---------------------------------------------------------------------------
# Documentation cleanup (reStructuredText -> short Markdown)

SUBSTITUTIONS: dict[str, str] = {}
SUBSTITUTION_OVERRIDES = {
    "uploadinput": "To upload a file, pass `InputFile.path` or `InputFile.bytes`.",
    "uploadinputnopath": "To upload a file, pass `InputFile.path` or `InputFile.bytes`.",
    "fileinputnopath": "Pass a `file_id` (`InputFile.fileId`) to send a file that exists on "
    "the Telegram servers (recommended), an HTTP URL (`InputFile.url`) for Telegram to get a "
    "file from the Internet, or upload a new one with `InputFile.path` / `InputFile.bytes`.",
    "fileinput": "Pass a `file_id` (`InputFile.fileId`) to send a file that exists on the "
    "Telegram servers (recommended), an HTTP URL (`InputFile.url`) for Telegram to get a file "
    "from the Internet, or upload a new one with `InputFile.path` / `InputFile.bytes`.",
    "parse_mode": "Mode for parsing entities. See `Constants.ParseMode` and formatting options "
    "for more details.",
    "sequenceclassargs": "",
    "sequenceargs": "",
    "tupleclassattrs": "",
    "alwaystuple": "",
    "toapikwargsarg": "",
    "toapikwargsattr": "",
    "toapikwargsbase": "",
    "captionentitiesattr": "Special entities like usernames, URLs, bot commands, etc. that "
    "appear in the caption.",
    "time-period-input": "",
    "time-period-int-deprecated": "",
    "datetime_localization": "",
    "timespan-int-deprecated": "",
}
CONSTANT_VALUES: dict[str, object] = {}


def load_substitutions(ptb_root: Path) -> None:
    for rst in (ptb_root / "docs" / "substitutions").glob("*.rst"):
        text = rst.read_text(encoding="utf-8")
        for m in re.finditer(r"^\.\. \|([\w-]+)\| replace:: (.*)$", text, re.M):
            SUBSTITUTIONS[m.group(1)] = m.group(2).strip()
    SUBSTITUTIONS.update(SUBSTITUTION_OVERRIDES)


def _role(match: re.Match) -> str:
    role, target = match.group(1), match.group(2).strip()
    m = re.match(r"^(.*?)\s*<([^>]*)>$", target)
    if m and m.group(1):
        target = m.group(1)
    target = target.lstrip("~!")
    if role == "tg-const":
        key = target.replace("telegram.constants.", "")
        if key in CONSTANT_VALUES:
            return str(CONSTANT_VALUES[key])
        return "`" + key + "`"
    for prefix in ("telegram.ext.", "telegram.constants.", "telegram."):
        if target.startswith(prefix):
            target = target[len(prefix):]
    if role == "obj":
        target = {"True": "true", "False": "false", "None": "none", "int": "Int",
                  "str": "String", "bool": "Bool", "float": "Float"}.get(target, target)
    if role in ("attr", "meth", "paramref", "func"):
        parts = target.split(".")
        parts[-1] = camel(parts[-1])
        target = ".".join(parts)
    if role in ("wiki", "term", "any", "ref", "mod", "exc", "data", "class", "const", "obj",
                "attr", "meth", "paramref", "func"):
        return "`" + target + "`"
    return "`" + target + "`"


def clean_rst(text: str) -> str:
    for _ in range(4):
        new = re.sub(r"\|([\w-]+)\|", lambda m: SUBSTITUTIONS.get(m.group(1), m.group(0)), text)
        if new == text:
            break
        text = new
    text = re.sub(r"\|[\w-]+\|", "", text)
    text = re.sub(r":([\w-]+):`([^`]+)`", _role, text)
    text = re.sub(r"`([^`<]+?)\s*<([^>]+)>`_+", r"[\1](\2)", text)
    text = re.sub(r"``([^`]+)``", r"`\1`", text)
    text = re.sub(r"(?<=\s)([A-Za-z]+)_(?=[\s.,;:)]|$)", r"\1", text)  # RST link `word_`
    text = re.sub(r"\s+", " ", text).strip()
    # Python-specific remarks that do not apply to the Lean bindings.
    text = re.sub(r"\s*Lastly you can pass an existing `[\w.]+` object to send\.", "", text)
    text = re.sub(r"\s*The enum members of this enumeration are instances of `\w+` and can be "
                  r"treated as such\.", "", text)
    text = re.sub(r"\s*Objects of this class are comparable in terms of equality\..*$", "", text)
    text = re.sub(r"\s*Converted to `datetime\.\w+`\.?", "", text)
    text = re.sub(r"\s*\(?[Ss]erialized to `datetime\.\w+`\)?\.?", "", text)
    # Lean block comments nest, so neither delimiter may appear in a doc comment.
    text = text.replace("-/", "- /").replace("/-", "/ -")
    return text


SECTION_RE = re.compile(
    r"^(Args|Arguments|Attributes|Returns|Raises|Examples?|Note|Notes|Tip|Hint|Warning|"
    r"Caution|Important|Keyword Args|Yields|See also|Available In|Use In)\s*:\s*$"
)


def doc_description(doc: str | None) -> str:
    """First paragraph of a docstring."""
    if not doc:
        return ""
    lines = inspect.cleandoc(doc).splitlines()
    para: list[str] = []
    for line in lines:
        s = line.strip()
        if not s:
            if para:
                break
            continue
        if SECTION_RE.match(s) or s.startswith(".."):
            break
        para.append(s)
    text = clean_rst(" ".join(para))
    if text.endswith(":"):
        # drop a trailing "the following types are supported:" whose list was cut off
        head, sep, _ = text[:-1].rpartition(". ")
        text = head + "." if sep else text[:-1] + "."
    return text


def doc_args(doc: str | None) -> dict[str, str]:
    """Parse the ``Args:`` section into {param: first paragraph of description}."""
    result: dict[str, str] = {}
    if not doc:
        return result
    lines = inspect.cleandoc(doc).splitlines()
    try:
        start = next(i for i, l in enumerate(lines) if l.strip() in ("Args:", "Arguments:"))
    except StopIteration:
        return result
    base_indent = None
    current: str | None = None
    buf: list[str] = []
    stopped_para = False

    def flush() -> None:
        if current is not None:
            result[current] = clean_rst(" ".join(buf))

    for line in lines[start + 1:]:
        if not line.strip():
            if current is not None:
                stopped_para = True
            continue
        indent = len(line) - len(line.lstrip())
        if base_indent is None:
            base_indent = indent
        if indent < base_indent:
            break
        if indent == base_indent:
            m = re.match(r"^\s*([\w*]+)\s*(\(.*?\))?\s*:\s*(.*)$", line)
            if m:
                flush()
                current = m.group(1).lstrip("*")
                buf = [m.group(3)]
                stopped_para = False
                continue
            break
        if current is not None and not stopped_para:
            if line.strip().startswith(".."):
                stopped_para = True
                continue
            buf.append(line.strip())
    flush()
    return result


def doc_comment(text: str, indent: str = "", width: int = 96) -> list[str]:
    text = text.strip()
    if not text:
        return []
    paras = [p for p in text.split("\n\n")]
    out_lines: list[str] = []
    for i, p in enumerate(paras):
        if i:
            out_lines.append("")
        if p.startswith("* ") or "\n* " in p:
            for item in p.split("\n"):
                wrapped = textwrap.wrap(item, width=width - len(indent), subsequent_indent="  ",
                                        break_long_words=False, break_on_hyphens=False)
                out_lines.extend(wrapped or [""])
        else:
            out_lines.extend(textwrap.wrap(p, width=width - len(indent),
                                           break_long_words=False, break_on_hyphens=False) or [""])
    if len(out_lines) == 1 and len(out_lines[0]) + len(indent) + 8 <= width:
        return [f"{indent}/-- {out_lines[0]} -/"]
    res = [f"{indent}/-- {out_lines[0]}"]
    for l in out_lines[1:]:
        res.append(f"{indent}{l}" if l else "")
    res[-1] = res[-1] + " -/" if res[-1] else f"{indent}-/"
    return res


# ---------------------------------------------------------------------------
# Lean type model


@dataclass(frozen=True)
class T:
    kind: str  # "prim" | "named" | "array" | "ref"
    name: str = ""
    elem: "T | None" = None

    def lean(self) -> str:
        if self.kind in ("prim", "named"):
            return self.name
        if self.kind == "ref":
            return self.name + "Ref"
        assert self.elem is not None
        return f"Array {paren(self.elem.lean())}"

    def named(self) -> set[str]:
        if self.kind in ("named", "ref"):
            return {self.name}
        if self.kind == "array":
            assert self.elem is not None
            return self.elem.named()
        return set()

    def with_refs(self, refs: set[str]) -> "T":
        if self.kind == "named" and self.name in refs:
            return T("ref", self.name)
        if self.kind == "array":
            assert self.elem is not None
            return T("array", elem=self.elem.with_refs(refs))
        return self


PRIM = {"int": "Int", "str": "String", "bool": "Bool", "float": "Float"}
INT, STRING, BOOL, FLOAT = (T("prim", n) for n in ("Int", "String", "Bool", "Float"))
CHAT_ID = T("prim", "ChatId")
INPUT_FILE = T("prim", "InputFile")
FILE_NAMES = {"FileInput", "InputFile", "FileLike", "FilePathInput"}
SEQ_NAMES = {"Sequence", "list", "List", "Collection", "tuple", "Tuple"}


class TypeError_(Exception):
    pass


def unquote(node: ast.expr) -> ast.expr:
    if isinstance(node, ast.Constant) and isinstance(node.value, str):
        return unquote(ast.parse(node.value, mode="eval").body)
    return node


def flatten_union(node: ast.expr) -> list[ast.expr]:
    node = unquote(node)
    if isinstance(node, ast.BinOp) and isinstance(node.op, ast.BitOr):
        return flatten_union(node.left) + flatten_union(node.right)
    if isinstance(node, ast.Subscript):
        base = dotted(node.value)
        if base in ("ODVInput", "DVInput", "Optional", "DefaultValue"):
            return flatten_union(node.slice) + [ast.Constant(None)]
        if base in ("Union", "typing.Union"):
            elts = node.slice.elts if isinstance(node.slice, ast.Tuple) else [node.slice]
            return [a for e in elts for a in flatten_union(e)]
    return [node]


def is_none(a: ast.expr) -> bool:
    return isinstance(a, ast.Constant) and a.value is None


def seq_elem(a: ast.expr) -> ast.expr | None:
    """Element annotation if ``a`` is a homogeneous sequence type."""
    if not isinstance(a, ast.Subscript):
        return None
    base = dotted(a.value)
    if base not in SEQ_NAMES:
        return None
    sl = a.slice
    if isinstance(sl, ast.Tuple):
        if base in ("tuple", "Tuple") and len(sl.elts) == 2 and isinstance(sl.elts[1], ast.Constant) \
                and sl.elts[1].value is Ellipsis:
            return sl.elts[0]
        return None
    if base in ("tuple", "Tuple"):
        return None
    return sl


class Model:
    def __init__(self) -> None:
        self.api_classes: set[str] = set()
        self.unions: dict[str, "Union"] = {}
        self.variant_of: dict[str, str] = {}

    def canon(self, name: str) -> str | None:
        name = name.split(".")[-1]
        if name in TYPE_ALIASES:
            return TYPE_ALIASES[name]
        if name in self.unions or name in self.api_classes:
            return name
        return None

    def resolve(self, node: ast.expr | None, *, owner: str, pname: str,
                prefer_object: bool = False) -> tuple[T, bool]:
        if node is None:
            raise TypeError_(f"{owner}.{pname}: missing annotation")
        if (owner, pname) in TYPE_OVERRIDES:
            atoms = flatten_union(node)
            return T("prim", TYPE_OVERRIDES[(owner, pname)]), any(is_none(a) for a in atoms)
        atoms = flatten_union(node)
        optional = any(is_none(a) for a in atoms)
        atoms = [a for a in atoms if not is_none(a)]
        return self.classify(atoms, owner=owner, pname=pname, prefer_object=prefer_object), optional

    def classify(self, atoms: list[ast.expr], *, owner: str, pname: str,
                 prefer_object: bool) -> T:
        where = f"{owner}.{pname}"
        names = [dotted(a) for a in atoms]
        if any(n in FILE_NAMES for n in names if n):
            return INPUT_FILE
        if "CorrectOptionIds" in names:
            return T("array", elem=INT)
        seqs = [e for e in (seq_elem(a) for a in atoms) if e is not None]
        if seqs:
            elem_atoms = [a for a in flatten_union(seqs[0]) if not is_none(a)]
            return T("array", elem=self.classify(elem_atoms, owner=owner, pname=pname,
                                                 prefer_object=True))
        # drop non-sequence generics such as Callable[...] or tuple[str, str]
        rest = [a for a in atoms if not isinstance(a, ast.Subscript) or
                dotted(a.value) == "Literal"]
        if not rest:
            raise TypeError_(f"{where}: cannot map {[ast.unparse(a) for a in atoms]}")
        atoms = rest
        names = [dotted(a) for a in atoms]
        if "dtm.datetime" in names:
            return INT
        if "TimePeriod" in names or "dtm.timedelta" in names:
            return FLOAT if "float" in names else INT
        if any(isinstance(a, ast.Subscript) for a in atoms):  # Literal[...]
            lits = [a for a in atoms if isinstance(a, ast.Subscript)]
            vals = lits[0].slice.elts if isinstance(lits[0].slice, ast.Tuple) else [lits[0].slice]
            if all(isinstance(v, ast.Constant) and isinstance(v.value, int) for v in vals):
                return INT
            return STRING
        sset = {n for n in names if n}
        if sset == {"int", "str"}:
            return CHAT_ID
        tg = []
        for n in sset:
            c = self.canon(n)
            if c is not None and n not in PRIM:
                tg.append(c)
        tg = sorted(set(tg))
        if "str" in sset and ("object" in sset or any(n.startswith("constants.") for n in sset)):
            return STRING
        if "str" in sset and tg and not prefer_object:
            return STRING
        if len(tg) == 1:
            return T("named", tg[0])
        if len(tg) > 1:
            for u in self.unions.values():
                if all(self.variant_of.get(c) == u.name for c in tg):
                    return T("named", u.name)
            raise TypeError_(f"{where}: ambiguous union {tg}")
        prims = [PRIM[n] for n in sset if n in PRIM]
        if prims == ["Float"] or set(prims) == {"Float", "Int"}:
            return FLOAT
        if len(prims) == 1:
            return T("prim", prims[0])
        raise TypeError_(f"{where}: cannot map {names}")


# ---------------------------------------------------------------------------
# PTB source model


@dataclass
class Param:
    name: str
    annotation: ast.expr | None
    has_default: bool


@dataclass
class PyClass:
    name: str
    bases: list[str]
    node: ast.ClassDef
    init: ast.FunctionDef | None
    doc: str | None
    class_consts: dict[str, ast.expr]
    dispatch: tuple[str, dict[str, str]] | None


def init_params(fn: ast.FunctionDef | ast.AsyncFunctionDef) -> tuple[list[Param], list[Param]]:
    a = fn.args
    pos = a.args[1:]
    defaults = [None] * (len(pos) - len(a.defaults)) + list(a.defaults)
    positional = [Param(arg.arg, arg.annotation, d is not None) for arg, d in zip(pos, defaults)]
    kwonly = [Param(arg.arg, arg.annotation, d is not None) for arg, d in zip(a.kwonlyargs, a.kw_defaults)]
    return positional, kwonly


def load_classes(root: Path) -> dict[str, PyClass]:
    classes: dict[str, PyClass] = {}
    for path in sorted(root.rglob("*.py")):
        rel = path.relative_to(root).parts
        if rel[0] in ("ext", "request") or path.name == "constants.py":
            continue
        tree = ast.parse(path.read_text(encoding="utf-8"))
        for node in tree.body:
            if not isinstance(node, ast.ClassDef):
                continue
            init = None
            consts: dict[str, ast.expr] = {}
            dispatch = None
            for item in node.body:
                if isinstance(item, ast.FunctionDef) and item.name == "__init__":
                    init = item
                elif isinstance(item, ast.AnnAssign) and isinstance(item.target, ast.Name) and item.value:
                    if item.target.id == "__DE_JSON_DISPATCH__":
                        dispatch = ast.literal_eval(item.value)
                    else:
                        consts[item.target.id] = item.value
                elif isinstance(item, ast.Assign) and len(item.targets) == 1 and \
                        isinstance(item.targets[0], ast.Name):
                    consts[item.targets[0].id] = item.value
            doc = ast.get_docstring(node)
            if doc is None:  # e.g. Message: the docstring follows a class attribute
                doc = next((s.value.value for s in node.body if isinstance(s, ast.Expr) and
                            isinstance(s.value, ast.Constant) and isinstance(s.value.value, str)),
                           None)
            classes[node.name] = PyClass(
                name=node.name,
                bases=[b for b in (dotted(x) for x in node.bases) if b],
                node=node,
                init=init,
                doc=doc,
                class_consts=consts,
                dispatch=dispatch,
            )
    return classes


def load_constants(path: Path) -> list[tuple[str, str, str | None, list[tuple[str, object, str | None]]]]:
    """Return [(class name, enum kind, doc, [(member, value, doc)])] and fill CONSTANT_VALUES."""
    tree = ast.parse(path.read_text(encoding="utf-8"))
    enums = []
    for node in tree.body:
        if isinstance(node, ast.AnnAssign) and isinstance(node.target, ast.Name) and \
                node.target.id == "BOT_API_VERSION_INFO" and isinstance(node.value, ast.Call):
            kw = {k.arg: ast.literal_eval(k.value) for k in node.value.keywords}
            CONSTANT_VALUES["BOT_API_VERSION"] = f"{kw['major']}.{kw['minor']}"
        if not isinstance(node, ast.ClassDef) or node.name.startswith("_"):
            continue
        bases = [dotted(b) for b in node.bases]
        kind = next((b for b in bases if b in ("StringEnum", "IntEnum", "FloatEnum")), None)
        if kind is None:
            continue
        members = []
        body = node.body
        for i, item in enumerate(body):
            target = value = None
            if isinstance(item, ast.Assign) and len(item.targets) == 1 and isinstance(item.targets[0], ast.Name):
                target, value = item.targets[0].id, item.value
            elif isinstance(item, ast.AnnAssign) and isinstance(item.target, ast.Name) and item.value:
                target, value = item.target.id, item.value
            if target is None or target.startswith("_") or not isinstance(value, ast.Constant):
                continue
            v = value.value
            if not isinstance(v, (str, int, float)) or isinstance(v, bool):
                continue
            mdoc = None
            if i + 1 < len(body) and isinstance(body[i + 1], ast.Expr) and \
                    isinstance(body[i + 1].value, ast.Constant) and isinstance(body[i + 1].value.value, str):
                mdoc = body[i + 1].value.value
            members.append((target, v, mdoc))
            CONSTANT_VALUES[f"{node.name}.{target}"] = v
        enums.append((node.name, kind, ast.get_docstring(node), members))
    return enums


# ---------------------------------------------------------------------------
# Lean API model


@dataclass
class Field:
    api: str  # JSON key
    lean: str  # Lean field name (with ? for optional)
    typ: T
    optional: bool
    doc: str


@dataclass
class Struct:
    name: str
    fields: list[Field]
    doc: str
    constants: list[tuple[str, str]] = field(default_factory=list)  # (key, Lean term)
    refs: set[str] = field(default_factory=set)


@dataclass
class Union:
    name: str
    variants: list[tuple[str, str, str | None]]  # (ctor, struct name, tag value)
    tag_key: str | None
    decodable: bool
    doc: str
    special: str | None = None


@dataclass
class Method:
    py: str
    api: str
    params: list[Field]
    ret: T | None  # None => MessageOrBool
    ret_lean: str
    doc: str


def field_lean_name(api: str, optional: bool) -> str:
    base = "fromUser" if api == "from" else camel(api)
    return base + "?" if optional else ident(base)


class Generator:
    def __init__(self, ptb_src: Path, out: Path) -> None:
        self.ptb_src = ptb_src
        self.out = out
        ptb_root = ptb_src.parent.parent
        load_substitutions(ptb_root)
        self.enums = load_constants(ptb_src / "constants.py")
        self.classes = load_classes(ptb_src)
        self.model = Model()
        self.structs: dict[str, Struct] = {}
        self.order: list[list[str]] = []
        self.warnings: list[str] = []

    # -- class hierarchy ---------------------------------------------------
    def is_tg(self, name: str, seen: frozenset = frozenset()) -> bool:
        if name == "TelegramObject":
            return True
        if name not in self.classes or name in seen:
            return False
        return any(self.is_tg(b.split(".")[-1], seen | {name}) for b in self.classes[name].bases)

    def subclasses(self, name: str) -> list[str]:
        return [c for c, k in self.classes.items() if name in [b.split(".")[-1] for b in k.bases]]

    def leaves(self, name: str) -> list[str]:
        out = []
        for c in self.subclasses(name):
            subs = self.subclasses(c)
            if subs and c not in ("Message",):
                out.extend(self.leaves(c))
            else:
                out.append(c)
        return out

    def params_of(self, cls: PyClass) -> list[Param]:
        c = cls
        while c.init is None:
            parent = next(b for b in c.bases if b in self.classes)
            c = self.classes[parent]
        assert c.init is not None
        return init_params(c.init)[0]

    def resolve_const(self, node: ast.expr, ctx_class: str | None) -> object:
        if isinstance(node, ast.Constant):
            return node.value
        name = dotted(node)
        if name is None:
            raise TypeError_(f"cannot resolve constant {ast.unparse(node)}")
        if name.startswith("constants."):
            name = name[len("constants."):]
        if name in CONSTANT_VALUES:
            return CONSTANT_VALUES[name]
        parts = name.split(".")
        if len(parts) == 2 and parts[0] in self.classes:
            c = self.classes[parts[0]]
            if parts[1] in c.class_consts:
                return self.resolve_const(c.class_consts[parts[1]], parts[0])
        raise TypeError_(f"cannot resolve constant {ast.unparse(node)} in {ctx_class}")

    def tag_value(self, cls: PyClass, tag_key: str) -> str | None:
        assert cls.init is not None
        for node in ast.walk(cls.init):
            if isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute) and \
                    node.func.attr == "__init__" and isinstance(node.func.value, ast.Call) and \
                    dotted(node.func.value.func) == "super":
                for kw in node.keywords:
                    if kw.arg in (tag_key, "media_type"):
                        return str(self.resolve_const(kw.value, cls.name))
                if node.args:
                    return str(self.resolve_const(node.args[0], cls.name))
        return None

    # -- building the model -----------------------------------------------
    def build(self) -> None:
        api = {n for n in self.classes if n not in SKIP_CLASSES and self.is_tg(n)}
        api.discard("InputMedia")
        abstract = {n for n in api if any(s in api for s in self.subclasses(n)) and n != "Message"}
        self.model.api_classes = api - abstract

        # unions
        for name in sorted(abstract | {"InputMedia"}):
            if name == "InputMedia":
                leaves = sorted(self.leaves("_BaseInputMedia"))
                cls_doc = self.classes["InputMedia"].doc
            else:
                leaves = sorted(self.leaves(name))
                cls_doc = self.classes[name].doc
            leaves = [l for l in leaves if l in self.model.api_classes]
            disp = self.classes[name].dispatch if name in self.classes else None
            tag_key = disp[0] if disp else UNION_TAG_KEYS.get(name)
            variants = []
            for leaf in leaves:
                if name == "MaybeInaccessibleMessage":
                    ctor = "message" if leaf == "Message" else "inaccessible"
                elif name == "InputMessageContent":
                    ctor = lower_first(leaf[len("Input"):-len("MessageContent")])
                elif leaf.startswith(name):
                    ctor = lower_first(leaf[len(name):])
                else:
                    ctor = lower_first(leaf)
                tag = None
                if disp:
                    tag = next((k for k, v in disp[1].items() if v == leaf), None)
                if tag is None and tag_key and name not in UNTAGGED_UNIONS and \
                        name != "MaybeInaccessibleMessage":
                    tag = self.tag_value(self.classes[leaf], tag_key)
                    if tag is None:
                        raise TypeError_(f"no tag for {leaf} in {name}")
                variants.append((ident(ctor), leaf, tag))
                self.model.variant_of[leaf] = name
            special = "maybe" if name == "MaybeInaccessibleMessage" else None
            self.model.unions[name] = Union(
                name=name,
                variants=variants,
                tag_key=None if name in UNTAGGED_UNIONS or special else tag_key,
                decodable=bool(disp) or special == "maybe",
                doc=doc_description(cls_doc),
                special=special,
            )
        # synthetic union ReplyMarkup
        self.model.unions["ReplyMarkup"] = Union(
            name="ReplyMarkup",
            variants=[("inlineKeyboard", "InlineKeyboardMarkup", None),
                      ("replyKeyboard", "ReplyKeyboardMarkup", None),
                      ("removeKeyboard", "ReplyKeyboardRemove", None),
                      ("forceReply", "ForceReply", None)],
            tag_key=None,
            decodable=False,
            doc="Additional interface options: an inline keyboard, a custom reply keyboard, "
                "instructions to remove a reply keyboard or to force a reply from the user.",
        )

        # structs
        for name in sorted(self.model.api_classes):
            cls = self.classes[name]
            union = self.model.unions.get(self.model.variant_of.get(name, ""))
            skip = set(PTB_EXTRA_CLASS_PARAMS) | PTB_EXTRA_CLASS_PARAMS_BY_CLASS.get(name, set())
            if union and union.tag_key:
                skip.add(union.tag_key)
            arg_docs = doc_args(cls.doc)
            if cls.init is None:
                parent = next(b for b in cls.bases if b in self.classes)
                arg_docs = {**doc_args(self.classes[parent].doc), **arg_docs}
            fields = []
            for p in self.params_of(cls):
                if p.name in skip:
                    continue
                api_name = "from" if p.name == "from_user" else p.name
                typ, optional = self.model.resolve(p.annotation, owner=name, pname=p.name)
                optional = optional or p.has_default
                fields.append(Field(api_name, field_lean_name(api_name, optional), typ, optional,
                                    arg_docs.get(p.name, "")))
            consts = list(CONSTANT_FIELDS.get(name, []))
            if union and union.tag_key:
                tag = next(v[2] for v in union.variants if v[1] == name)
                consts.insert(0, (union.tag_key, lean_str(str(tag))))
            self.structs[name] = Struct(name, fields, doc_description(cls.doc), consts)

        self.order_types()

    def deps(self, name: str) -> set[str]:
        if name in self.structs:
            out: set[str] = set()
            for f in self.structs[name].fields:
                out |= f.typ.named()
            return out
        return {v[1] for v in self.model.unions[name].variants}

    def order_types(self) -> None:
        nodes = sorted(set(self.structs) | set(self.model.unions))
        index: dict[str, int] = {}
        low: dict[str, int] = {}
        stack: list[str] = []
        on_stack: set[str] = set()
        sccs: list[list[str]] = []
        counter = [0]
        sys.setrecursionlimit(10000)

        def strong(v: str) -> None:
            index[v] = low[v] = counter[0]
            counter[0] += 1
            stack.append(v)
            on_stack.add(v)
            for w in sorted(self.deps(v)):
                if w not in index:
                    strong(w)
                    low[v] = min(low[v], low[w])
                elif w in on_stack:
                    low[v] = min(low[v], index[w])
            if low[v] == index[v]:
                comp = []
                while True:
                    w = stack.pop()
                    on_stack.discard(w)
                    comp.append(w)
                    if w == v:
                        break
                sccs.append(comp)

        for n in nodes:
            if n not in index:
                strong(n)

        for comp in sccs:
            if len(comp) == 1 and comp[0] not in self.deps(comp[0]):
                self.order.append(comp)
                continue
            members = set(comp)
            # unions last; among structs the most referenced ("hub") last
            incoming = {m: sum(1 for o in comp if m in self.deps(o)) for m in comp}
            ordered = sorted(comp, key=lambda m: (m in self.model.unions, incoming[m], m))
            pos = {m: i for i, m in enumerate(ordered)}
            for m in ordered:
                if m in self.model.unions:
                    for v in self.model.unions[m].variants:
                        if v[1] in members and pos[v[1]] >= pos[m]:
                            raise TypeError_(f"cannot order union {m} before variant {v[1]}")
                    continue
                st = self.structs[m]
                refs = {d for d in self.deps(m) if d in members and pos[d] >= pos[m]}
                st.refs = refs
                for f in st.fields:
                    f.typ = f.typ.with_refs(refs)
            self.order.append(ordered)

    # -- decodability ------------------------------------------------------
    def decodable_type(self, t: T, memo: dict[str, bool]) -> bool:
        if t.kind == "prim":
            return t.name != "InputFile"
        if t.kind == "ref":
            return True
        if t.kind == "array":
            assert t.elem is not None
            return self.decodable_type(t.elem, memo)
        return self.decodable(t.name, memo)

    def decodable(self, name: str, memo: dict[str, bool] | None = None) -> bool:
        memo = {} if memo is None else memo
        if name in memo:
            return memo[name]
        memo[name] = True
        if name in self.structs:
            ok = all(self.decodable_type(f.typ, memo) for f in self.structs[name].fields)
        else:
            u = self.model.unions[name]
            ok = u.decodable and all(self.decodable(v[1], memo) for v in u.variants)
        memo[name] = ok
        return ok

    def has_files_type(self, t: T) -> bool:
        if t.kind == "prim":
            return t.name == "InputFile"
        if t.kind == "array":
            assert t.elem is not None
            return self.has_files_type(t.elem)
        if t.kind == "ref":
            return False
        return self.has_files(t.name)

    def has_files(self, name: str, seen: frozenset = frozenset()) -> bool:
        if name in seen:
            return False
        seen = seen | {name}
        if name in self.structs:
            return any(self.has_files_type(f.typ) for f in self.structs[name].fields)
        return any(self.has_files(v[1], seen) for v in self.model.unions[name].variants)

    # -- methods -----------------------------------------------------------
    def methods(self) -> list[Method]:
        tree = ast.parse((self.ptb_src / "_bot.py").read_text(encoding="utf-8"))
        bot = next(n for n in tree.body if isinstance(n, ast.ClassDef) and n.name == "Bot")
        out = []
        for fn in bot.body:
            if not isinstance(fn, ast.AsyncFunctionDef) or fn.name.startswith("_") or \
                    fn.name in SKIP_METHODS:
                continue
            api = None
            data_keys: set[str] = set()
            for node in ast.walk(fn):
                if isinstance(node, ast.Call) and api is None:
                    for a in node.args:
                        if isinstance(a, ast.Constant) and isinstance(a.value, str) and \
                                re.fullmatch(r"[a-z]+[A-Za-z]*", a.value):
                            api = a.value
                            break
                if isinstance(node, ast.Dict):
                    data_keys |= {k.value for k in node.keys if isinstance(k, ast.Constant)}
                if isinstance(node, ast.Call):
                    data_keys |= {kw.arg for kw in node.keywords if kw.arg}
            if api is None:
                self.warnings.append(f"no API name for {fn.name}")
                continue
            positional, _ = init_params(fn)
            arg_docs = doc_args(ast.get_docstring(fn))
            params: list[Field] = []
            for p in positional:
                typ, optional = self.model.resolve(p.annotation, owner=fn.name, pname=p.name)
                optional = (optional or p.has_default) and p.name not in REQUIRED_OVERRIDES.get(fn.name, set())
                params.append(Field(p.name, ident(camel(p.name)), typ, optional, arg_docs.get(p.name, "")))
                if data_keys and p.name not in data_keys:
                    self.warnings.append(f"{fn.name}: parameter {p.name} not found in request data")
            params.sort(key=lambda f: f.optional)  # stable: required first
            ret_node = unquote(fn.returns) if fn.returns is not None else None
            ret: T | None
            if ret_node is not None and {dotted(a) for a in flatten_union(ret_node)} == {"Message", "bool"}:
                ret, ret_lean = None, "MessageOrBool"
            else:
                ret, opt = self.model.resolve(fn.returns, owner=fn.name, pname="<return>",
                                              prefer_object=True)
                if opt:
                    raise TypeError_(f"{fn.name}: optional return type")
                ret_lean = ret.lean()
            out.append(Method(fn.name, api, params, ret, ret_lean,
                              doc_description(ast.get_docstring(fn))))
        return out

    # -- emission: types ---------------------------------------------------
    def emit_struct(self, st: Struct, out: list[str]) -> None:
        anchor = st.name.lower()
        doc = (st.doc + "\n\n" if st.doc else "") + f"<{API_DOCS}#{anchor}>"
        out.extend(doc_comment(doc))
        if not st.fields:
            out.append(f"structure {st.name}")
            out.append(f"deriving instance Inhabited for {st.name}")
        else:
            out.append(f"structure {st.name} where")
            for f in st.fields:
                fdoc = f.doc
                if f.typ.kind == "ref" or (f.typ.elem is not None and f.typ.elem.kind == "ref"):
                    target = next(iter(f.typ.named()))
                    acc = camel(f.api) + "?"
                    fdoc = (fdoc + " " if fdoc else "") + \
                        f"(Kept as raw JSON to break a type cycle; use `{st.name}.{acc}` " \
                        f"to decode it as `{target}`.)"
                out.extend(doc_comment(fdoc, "  "))
                if f.optional:
                    out.append(f"  {f.lean} : Option {paren(f.typ.lean())} := none")
                else:
                    out.append(f"  {f.lean} : {f.typ.lean()}")
            out.append("  deriving Inhabited")
        out.append("")
        big = len(st.fields) > 40
        if self.decodable(st.name):
            if big:
                out.append("set_option maxHeartbeats 2000000 in")
                out.append("set_option maxRecDepth 8192 in")
            out.append(f"instance : FromJson {st.name} where")
            if not st.fields:
                out.append("  fromJson? _ := pure {}")
            else:
                out.append("  fromJson? j := do")
                for f in st.fields:
                    var = "f_" + f.lean.strip("«»")
                    fn = "opt" if f.optional else "req"
                    ty = f"Option {paren(f.typ.lean())}" if f.optional else f.typ.lean()
                    out.append(f"    let {var} : {ty} ← JsonUtil.{fn} j {lean_str(f.api)}")
                assigns = [f"{f.lean} := f_{f.lean.strip('«»')}" for f in st.fields]
                out.append("    pure {")
                for i, a in enumerate(assigns):
                    sep = "," if i < len(assigns) - 1 else " }"
                    out.append(f"      {a}{sep}")
            out.append("")
        if big:
            out.append("set_option maxHeartbeats 2000000 in")
            out.append("set_option maxRecDepth 8192 in")
        out.append(f"instance : ToJson {st.name} where")
        items = [f"JsonUtil.field {lean_str(k)} {v}" for k, v in st.constants]
        for f in st.fields:
            fn = "optField" if f.optional else "field"
            items.append(f"JsonUtil.{fn} {lean_str(f.api)} x.{f.lean}")
        var = "x" if st.fields else "_"
        if not items:
            out.append(f"  toJson {var} := JsonUtil.obj []")
        else:
            out.append(f"  toJson {var} := JsonUtil.obj [")
            for i, it in enumerate(items):
                sep = "," if i < len(items) - 1 else "]"
                out.append(f"    {it}{sep}")
        out.append("")
        if self.has_files(st.name):
            parts = [f"HasInputFiles.inputFiles x.{f.lean}" for f in st.fields if self.has_files_type(f.typ)]
            out.append(f"instance : HasInputFiles {st.name} where")
            out.append(f"  inputFiles x := {' ++ '.join(parts)}")
            out.append("")

    def emit_union(self, u: Union, out: list[str]) -> None:
        doc = u.doc
        if u.name != "ReplyMarkup":
            anchor = u.name.lower()
            doc = (doc + "\n\n" if doc else "") + f"<{API_DOCS}#{anchor}>"
        out.extend(doc_comment(doc))
        out.append(f"inductive {u.name} where")
        for ctor, st, _ in u.variants:
            out.append(f"  | {ctor} (value : {st})")
        if u.special != "maybe":
            out.extend(doc_comment("A variant this version of the library does not know about, "
                                   "kept as raw JSON (can also be used to send raw JSON).", "  "))
            out.append("  | unknown (json : Json)")
        out.append("  deriving Inhabited")
        out.append("")
        out.append(f"instance : ToJson {u.name} where")
        out.append("  toJson")
        for ctor, _, _ in u.variants:
            out.append(f"    | .{ctor} v => toJson v")
        if u.special != "maybe":
            out.append("    | .unknown j => j")
        out.append("")
        if self.decodable(u.name):
            out.append(f"instance : FromJson {u.name} where")
            out.append("  fromJson? j := do")
            if u.special == "maybe":
                out.append("    let date : Int ← JsonUtil.req j \"date\"")
                out.append("    if date == 0 then")
                out.append(f"      {u.name}.inaccessible <$> fromJson? j")
                out.append("    else")
                out.append(f"      {u.name}.message <$> fromJson? j")
            else:
                assert u.tag_key
                out.append(f"    let tag : String ← JsonUtil.req j {lean_str(u.tag_key)}")
                out.append("    match tag with")
                for ctor, _, tag in u.variants:
                    out.append(f"    | {lean_str(str(tag))} => {u.name}.{ctor} <$> fromJson? j")
                out.append(f"    | _ => pure ({u.name}.unknown j)")
            out.append("")
        for ctor, st, _ in u.variants:
            out.append(f"instance : Coe {st} {u.name} := ⟨{u.name}.{ctor}⟩")
        out.append("")
        if self.has_files(u.name):
            out.append(f"instance : HasInputFiles {u.name} where")
            out.append("  inputFiles")
            for ctor, st, _ in u.variants:
                rhs = "HasInputFiles.inputFiles v" if self.has_files(st) else "#[]"
                v = "v" if self.has_files(st) else "_"
                out.append(f"    | .{ctor} {v} => {rhs}")
            if u.special != "maybe":
                out.append("    | .unknown _ => #[]")
            out.append("")

    def emit_ref_decl(self, target: str, out: list[str]) -> None:
        out.extend(doc_comment(
            f"A `{target}` kept as raw JSON and decoded on demand with `{target}Ref.get?`.\n\n"
            "Lean structures cannot contain themselves directly, so fields that would make the "
            "type graph cyclic use this wrapper instead."))
        out.append(f"structure {target}Ref where")
        out.append("  json : Json")
        out.append("  deriving Inhabited")
        out.append("")
        out.append(f"instance : ToJson {target}Ref := ⟨{target}Ref.json⟩")
        out.append(f"instance : FromJson {target}Ref := ⟨fun j => pure ⟨j⟩⟩")
        out.append("")

    def emit_ref_helpers(self, target: str, out: list[str]) -> None:
        out.append(f"/-- Decode the referenced `{target}`. -/")
        out.append(f"def {target}Ref.get (r : {target}Ref) : Except String {target} := fromJson? r.json")
        out.append(f"/-- Decode the referenced `{target}`, or `none` if decoding fails. -/")
        out.append(f"def {target}Ref.get? (r : {target}Ref) : Option {target} := r.get.toOption")
        out.append(f"/-- Wrap a `{target}` value. -/")
        out.append(f"def {target}Ref.ofValue (v : {target}) : {target}Ref := ⟨toJson v⟩")
        out.append(f"instance : Coe {target} {target}Ref := ⟨{target}Ref.ofValue⟩")
        out.append("")

    def emit_ref_accessors(self, st: Struct, out: list[str]) -> None:
        for f in st.fields:
            t = f.typ
            if t.kind == "ref":
                target = t.name
                body = f"x.{f.lean}.bind {target}Ref.get?" if f.optional else f"x.{f.lean}.get?"
                ret = f"Option {target}"
            elif t.kind == "array" and t.elem is not None and t.elem.kind == "ref":
                target = t.elem.name
                ret = f"Option (Array {target})" if f.optional else f"Array {target}"
                body = (f"x.{f.lean}.map (·.filterMap {target}Ref.get?)" if f.optional
                        else f"x.{f.lean}.filterMap {target}Ref.get?")
            else:
                continue
            acc = camel(f.api) + "?"
            out.append(f"/-- `{f.api}`, decoded. -/")
            out.append(f"def {st.name}.{acc} (x : {st.name}) : {ret} := {body}")
        out.append("")

    def rename_ref_fields(self) -> None:
        for st in self.structs.values():
            for f in st.fields:
                t = f.typ
                if t.kind == "ref" or (t.kind == "array" and t.elem is not None and t.elem.kind == "ref"):
                    base = ("fromUser" if f.api == "from" else camel(f.api)) + "Ref"
                    f.lean = base + "?" if f.optional else ident(base)

    def header(self, imports: list[str]) -> list[str]:
        version = CONSTANT_VALUES.get("BOT_API_VERSION", "?")
        lines = [
            "/-",
            "This file was generated by `codegen/gen.py` from python-telegram-bot",
            f"(Telegram Bot API {version}). Do not edit it by hand; re-run the generator instead.",
            "-/",
        ]
        lines += [f"import {i}" for i in imports]
        lines += [
            "",
            "set_option linter.unusedVariables false",
            "",
            "open Lean (Json ToJson FromJson toJson fromJson?)",
            "",
            "namespace Telegram",
            "",
        ]
        return lines

    def emit_types(self) -> str:
        self.rename_ref_fields()
        out = self.header(["Telegram.Json", "Telegram.Basic"])
        for comp in self.order:
            ref_targets = sorted({r for m in comp if m in self.structs for r in self.structs[m].refs})
            for r in ref_targets:
                self.emit_ref_decl(r, out)
            for m in comp:
                if m in self.structs:
                    self.emit_struct(self.structs[m], out)
                else:
                    self.emit_union(self.model.unions[m], out)
                if m == "InputMedia":
                    out.append("/-- Media that can be attached to a poll (Bot API alias). -/")
                    out.append("abbrev InputPollMedia := InputMedia")
                    out.append("/-- Media that can be attached to a poll option (Bot API alias). -/")
                    out.append("abbrev InputPollOptionMedia := InputMedia")
                    out.append("")
            for r in ref_targets:
                self.emit_ref_helpers(r, out)
            for m in comp:
                if m in self.structs and self.structs[m].refs:
                    self.emit_ref_accessors(self.structs[m], out)
        out += [
            "/-- Result of edit methods: the edited `Message`, or `true` when the edited message",
            "is an inline message (which the bot cannot see). -/",
            "inductive MessageOrBool where",
            "  | message (value : Message)",
            "  | bool (value : Bool)",
            "  deriving Inhabited",
            "",
            "instance : FromJson MessageOrBool where",
            "  fromJson? j := match j with",
            "    | Lean.Json.bool b => pure (MessageOrBool.bool b)",
            "    | _ => MessageOrBool.message <$> fromJson? j",
            "",
            "instance : ToJson MessageOrBool where",
            "  toJson",
            "    | .message m => toJson m",
            "    | .bool b => toJson b",
            "",
            "/-- The edited message, if Telegram returned one. -/",
            "def MessageOrBool.message? : MessageOrBool → Option Message",
            "  | .message m => some m",
            "  | .bool _ => none",
            "",
            "end Telegram",
            "",
        ]
        return "\n".join(out)

    # -- emission: methods -------------------------------------------------
    def emit_methods(self, methods: list[Method]) -> str:
        out = self.header(["Telegram.Bot"])
        for m in methods:
            doc = m.doc + f"\n\n<{API_DOCS}#{m.api.lower()}>"
            documented = [p for p in m.params if p.doc]
            if documented:
                doc += "\n\nParameters:\n" + "\n".join(f"* `{p.lean.strip('«»')}`: {p.doc}" for p in documented)
            out.extend(doc_comment(doc))
            sig = [f"def Bot.{m.api} (bot : Bot)"]
            for p in m.params:
                if p.optional:
                    sig.append(f"    ({p.lean} : Option {paren(p.typ.lean())} := none)")
                else:
                    sig.append(f"    ({p.lean} : {p.typ.lean()})")
            out.append(sig[0] + ("" if len(sig) > 1 else ""))
            out.extend(sig[1:])
            out.append(f"    : TelegramM {paren(m.ret_lean)} := do")
            out.append("  let rd : RequestData := {}")
            names = {p.api for p in m.params}
            for p in m.params:
                out.append("  let rd := " + self.param_expr(m, p, names))
            extra = ""
            if m.api == "getUpdates":
                extra = " (requestTimeout := some (bot.timeout + (timeout.getD 0).toNat))"
            out.append(f"  bot.call {lean_str(m.api)} rd{extra}")
            out.append("")
        out += ["end Telegram", ""]
        return "\n".join(out)

    def param_expr(self, m: Method, p: Field, names: set[str]) -> str:
        key = lean_str(p.api)
        v = p.lean
        suffix = "Opt" if p.optional else ""
        if p.optional:
            if p.api in DEFAULTED_BOOL_PARAMS:
                v = f"(Util.orElse {v} bot.defaults.{DEFAULTED_BOOL_PARAMS[p.api]})"
            elif p.api == "link_preview_options":
                v = f"(Util.orElse {v} bot.defaults.linkPreviewOptions)"
            elif p.api.endswith("parse_mode"):
                prefix = p.api[: -len("parse_mode")]
                ents = [prefix + "entities"] if prefix else ["entities", "caption_entities"]
                given = [camel(e) for e in ents if e in names]
                cond = " || ".join(f"{g}.isSome" for g in given) if given else "false"
                v = f"(bot.defaults.parseModeFor {v} ({cond}))"
        if self.has_files_type(p.typ):
            if p.typ == INPUT_FILE and (p.api not in ATTACH_PARAMS or (m.py, p.api) in ATTACH_EXCEPTIONS):
                return f"rd.addFile{suffix} {key} {v}"
            return f"rd.addWithFiles{suffix} {key} {v}"
        return f"rd.add{suffix} {key} {v}"

    # -- emission: constants -----------------------------------------------
    def emit_constants(self) -> str:
        version = CONSTANT_VALUES.get("BOT_API_VERSION", "?")
        out = [
            "/-",
            "This file was generated by `codegen/gen.py` from python-telegram-bot",
            f"(Telegram Bot API {version}). Do not edit it by hand; re-run the generator instead.",
            "-/",
            "",
            "/-! String and integer constants of the Bot API (from `telegram.constants`). -/",
            "",
            "namespace Telegram.Constants",
            "",
            "/-- The Bot API version these bindings were generated for. -/",
            f"def botApiVersion : String := {lean_str(str(version))}",
            "",
        ]
        for name, kind, doc, members in self.enums:
            if not members:
                continue
            # a namespace cannot carry a `/--` doc comment; use a section comment instead
            out.extend(l.replace("/--", "/-!", 1) for l in doc_comment(doc_description(doc)))
            out.append(f"namespace {name}")
            out.append("")
            seen = set()
            for member, value, mdoc in members:
                lname = ident(camel(member.lower()))
                if lname in seen:
                    continue
                seen.add(lname)
                d = doc_description(mdoc) if mdoc else ""
                d = re.sub(r"^`(String|Int|Float)`:\s*", "", d)
                out.extend(doc_comment(d))
                if isinstance(value, str):
                    out.append(f"def {lname} : String := {lean_str(value)}")
                elif isinstance(value, int):
                    lit = str(value) if value >= 0 else f"({value})"
                    out.append(f"def {lname} : Int := {lit}")
                else:
                    out.append(f"def {lname} : Float := {value!r}")
            out.append("")
            out.append(f"end {name}")
            out.append("")
        out += ["end Telegram.Constants", ""]
        return "\n".join(out)

    # -- main --------------------------------------------------------------
    def run(self) -> None:
        self.build()
        methods = self.methods()
        targets = {
            "Telegram/Types.lean": self.emit_types(),
            "Telegram/Methods.lean": self.emit_methods(methods),
            "Telegram/Constants.lean": self.emit_constants(),
        }
        for rel, text in targets.items():
            path = self.out / rel
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text, encoding="utf-8", newline="\n")
            print(f"wrote {path} ({text.count(chr(10))} lines)")
        not_decodable = sorted(n for n in self.structs if not self.decodable(n))
        print(f"{len(self.structs)} structures, {len(self.model.unions)} unions, "
              f"{len(methods)} methods")
        print("encode-only types:", ", ".join(not_decodable))
        for comp in self.order:
            refs = {m: sorted(self.structs[m].refs) for m in comp if m in self.structs and self.structs[m].refs}
            if refs:
                print("cycle broken with refs:", refs)
        for w in self.warnings:
            print("warning:", w)


def main() -> None:
    if len(sys.argv) < 2:
        print(__doc__)
        sys.exit(1)
    ptb_src = Path(sys.argv[1]).resolve()
    out = Path(sys.argv[2]).resolve() if len(sys.argv) > 2 else Path(__file__).resolve().parent.parent
    Generator(ptb_src, out).run()


if __name__ == "__main__":
    main()
