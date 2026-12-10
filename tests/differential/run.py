import base64
import collections
import datetime
import email
import email.policy
import email.utils
import os
import random
import re
import subprocess
import sys
import tempfile
from email.header import decode_header, make_header
from email.message import EmailMessage

HERE = os.path.dirname(os.path.abspath(__file__))

INTENDED = {
    "display name split at an encoded-word boundary":
        "email.headerregistry keeps the white space between adjacent encoded words in a display name "
        "(CPython gh-128110); the legacy decoder, email.header.decode_header, reads the exact name",
    "display name white space collapsed":
        "email.headerregistry turns each decoded run of white space in a display name into one space; "
        "email.header.decode_header reads the exact name",
    "filename stripped or unquoted":
        "Message.get_filename strips surrounding white space and removes surrounding quotes or angle "
        "brackets (email.utils.unquote) from the decoded value",
    "message/global read as a message without decoding":
        "the feed parser reads every message/* body as a message before undoing its transfer encoding, "
        "though RFC 6532 section 3.5 permits base64 for message/global; the legacy parser's payload "
        "decodes to the exact bytes",
    "white space of a fold after the colon kept":
        "before Python 3.13, EmailPolicy.header_source_parse strips white space from the first line only, "
        "so a field folded straight after its colon, as RFC 5322 section 2.2.3 allows and Python's own "
        "SMTP policy writes, reads with the fold's white space in front",
    "identifier outside RFC 5322 rewritten":
        "the References parser rewrites an identifier that is not an RFC 5322 section 3.6.4 msg-id, which "
        "the library passes on as an old message may carry it; the legacy parser reads the exact field",
    "date outside Python's datetime":
        "RFC 5322 section 3.3 allows a year past 9999 and a zone of +2400 or -2400, which datetime cannot "
        "hold, so email.headerregistry records a defect; email.utils.parsedate_tz reads the exact fields",
}


class Symbol(str):
    pass


def scheme_datum(x):
    if x is None or x is False:
        return "#f"
    if x is True:
        return "#t"
    if isinstance(x, Symbol):
        return str(x)
    if isinstance(x, int):
        return str(x)
    if isinstance(x, str):
        return '"' + "".join(c if " " <= c <= "~" and c not in '"\\' else "\\x%x;" % ord(c) for c in x) + '"'
    if isinstance(x, (bytes, bytearray)):
        return "#vu8(" + " ".join(str(b) for b in x) + ")"
    if isinstance(x, (list, tuple)):
        return "(" + " ".join(scheme_datum(e) for e in x) + ")"
    raise TypeError(x)


WORDS = ["Re:", "Fwd:", "hello", "world", "café", "naïve", "Grüße", "日本語", "\U0001F600", "=?", "?=",
         "=?utf-8?q?x?=", "_", "a=b", '"quoted"', "(comment)", "Жизнь", "e\u0301", "x" * 90, "ü" * 40,
         "Ölçü", "señor", "Ελληνικά", "שלום", "مرحبا", "abc,def", "semi;colon", "<angle>", "a@b.c",
         "\u00a0nbsp", "\u3000ideo", "\u2028", "\u0085", "\u200b", "\ufeff", "tab\there", "%41", "=3D",
         "https://example.com/a/very/long/path/that/exceeds/the/limit/of/one/line/for/sure/yes", "ß", "İ",
         "\U00010348", "\\", "'", "*", "!", "+", "-", "/", "=", "?", "a" * 75, "a" * 76, "é" * 30,
         " " * 80, "\t" * 3]

NAMES = ["Mary Smith", "Smith, Mary", "John Q. Public", "Jörg Müller", "山田太郎", 'say "hi"',
         "back\\slash", "José", "=?UTF-8?Q?x?=", "Ελένη Παπαδοπούλου", "x" * 100, "Ünïcödé " * 12,
         "Müller, Jörg", "O'Brien", "a.b", "(paren)", "<angle>", "a@b", "trailing.", ".leading",
         "two  spaces", " padded ", "tab\tname", "日本 太郎 (会社)", "\U0001F600 Smiley", "Dr. Ünal",
         "a" * 73, "a" * 74, '"' * 70, "\\" * 70, "=?", "?=", "Re: x", "x;y", "[list]", "a:b",
         "Ⅷ", "\u00a0", "ab\u0301c", "x" * 30 + " " + "é" * 30, None]

LOCAL_PARTS = ["mary", "first.last", "john smith", "a+tag", "o'brien", "x", "a..b", ".a", "a.", 'a"b',
               "a\\b", "a@b", "a(b)", "a,b", "!#$%&'*+-/=?^_`{|}~", "a" * 64, "UPPER", "a b c"]

# Each domain's A-label form as the idna package 3.21 gives it with
# uts46=True, non-transitional; None where it refuses the domain, and for
# the trailing dot it accepts, which RFC 5321 section 4.1.2 allows in no mail
# domain.
DOMAINS = {
    "example.com": "example.com",
    "bücher.example": "xn--bcher-kva.example",
    "münchen.de": "xn--mnchen-3ya.de",
    "例子.公司": "xn--fsqu00a.xn--55qx5d",
    "παράδειγμα.δοκιμή": "xn--hxajbheg2az3al.xn--jxalpdlp",
    "BÜCHER.example": "xn--bcher-kva.example",
    "mail.xn--bcher-kva.example": "mail.xn--bcher-kva.example",
    "XN--BCHER-KVA.example": "xn--bcher-kva.example",
    "日本語。jp": "xn--wgv71a119e.jp",
    "例子．公司": "xn--fsqu00a.xn--55qx5d",
    "mu\u0308nchen.de": "xn--mnchen-3ya.de",
    "Example.COM": "example.com",
    "a-b.c-d.example": "a-b.c-d.example",
    "ΑΣ.gr": "xn--mxa0b.gr",
    "ς.gr": "xn--3xa.gr",
    "ｇｍａｉｌ．ｃｏｍ": "gmail.com",
    "ＥＸＡＭＰＬＥ．ｃｏｍ": "example.com",
    "𝐞𝐱𝐚𝐦𝐩𝐥𝐞.com": "example.com",
    "ﬁ.example": "fi.example",
    "straße.de": "xn--strae-oqa.de",
    "İstanbul.tr": "xn--istanbul-o0e.tr",
    "щ.рф": "xn--y1a.xn--p1ai",
    "тест.рф": "xn--e1aybc.xn--p1ai",
    "שלום.com": "xn--9dbne9b.com",
    "مثال.إختبار": "xn--mgbh0fb.xn--kgbechtv",
    "ex\u0430mple.com": "xn--exmple-4nf.com",
    "a\u00adb.com": "ab.com",
    "exa\ufeffmple.com": "example.com",
    "exa\u200bmple.com": "example.com",
    "a.b.c.d.e.f.g.example": "a.b.c.d.e.f.g.example",
    "x" * 63 + ".com": "x" * 63 + ".com",
    "x" * 63 + "." + "y" * 63 + "." + "z" * 63 + "." + "w" * 61:
        "x" * 63 + "." + "y" * 63 + "." + "z" * 63 + "." + "w" * 61,
    "x" * 63 + "." + "y" * 63 + "." + "z" * 63 + "." + "w" * 62: None,
    "x" * 64 + ".com": None,
    "xn--zz.example": None,
    "xn--a.com": None,
    "xn--bcher-kva.xn--zz.example": None,
    "b\U0001F600cher.example": None,
    "1שלום.com": None,
    "\u2474.com": None,
    "exa_mple.com": None,
    "example..com": None,
    ".example.com": None,
    "example.com.": None,
    "-example.com": None,
    "a.b-.com": None,
    "exa mple.com": None,
    "exa<mple.com": None,
    "exa;mple.com": None,
    'exa"mple.com': None,
    "exa=?mple.com": None,
    "exam\u2028ple.com": None,
    "exa\x85mple.com": None,
    "exa\U000e0001mple.com": None,
    "": None,
}

FILENAMES = ["report.pdf", "my report (final).pdf", "résumé.pdf", "日本語のファイル.txt", "\U0001F600.png",
             'say "hi".txt', "%41'*;=.bin", "a" * 150 + ".dat", "Ελληνικά " * 10 + ".doc", " leading.txt",
             "trailing .txt", "a;b.txt", "a=b.txt", "a'b.txt", "a*b.txt", "a%b.txt", "dir/x.txt", "..\\x.txt",
             "=?UTF-8?Q?x?=.txt", "x\u0301.txt", "x" * 66, "x" * 67, "x" * 68, "é" * 25, "a b" * 30,
             '"' * 40, "\\" * 40, "\u00a0.txt", "--=_boundary.txt", "ü" * 200, '"quoted".txt', "<angle>.txt",
             "*", "'", "%"]

CONTENT_TYPES = ["application/octet-stream", "image/png", "text/plain", "application/pdf", "Application/X-Weird",
                 "text/html", "message/global", "Text/CSV"]

REFUSED_CONTENT_TYPES = ["message/rfc822", "multipart/mixed", "MESSAGE/Partial", "message/external-body",
                         "application/pdf; name=x", "text/", "image/p@g"]

HEADER_NAMES = ["X-Note", "X-" + "L" * 60, "X-" + "L" * 73, "X-Mailer", "Comments"]

DATE_HEADER_NAMES = ["Resent-Date", "X-Original-Date", "X-" + "D" * 60, "X-" + "D" * 73]

HEADER_KINDS = {"date": "date", "resent-date": "date", "subject": "text", "comments": "text"}
HEADER_KINDS.update((name, "address") for name in [
    "from", "sender", "reply-to", "to", "cc", "bcc",
    "resent-from", "resent-sender", "resent-to", "resent-cc", "resent-bcc"])
HEADER_KINDS.update((name, "message-id") for name in ["message-id", "in-reply-to", "references", "resent-message-id"])

SINGLE_VALUE_HEADER_NAMES = {"sender", "resent-sender", "message-id", "resent-message-id"}

ADDRESS_HEADER_NAMES = ["Resent-To", "Resent-Cc", "Resent-From", "Resent-Sender"]

MESSAGE_ID_HEADER_NAMES = ["In-Reply-To", "Resent-Message-ID"]

MISTYPED_HEADER_NAMES = {
    "text": ["To", "date", "Message-ID", "Resent-Date", "In-Reply-To", "references", "Resent-Bcc", "Sender",
             "Resent-Message-ID"],
    "date": ["Subject", "To", "Message-ID", "Comments", "resent-from"],
    "address": ["Subject", "Date", "Message-ID", "In-Reply-To", "Comments", "resent-date"],
    "message-id": ["To", "Subject", "Date", "Resent-From", "comments"],
}

# A refusal counts only when the library's message names a reason the harness
# predicted, so a case refused for some other reason cannot pass for it.
MESSAGE_REASONS = {
    "control character in a header field": {
        "control character in a display name", "control character in an address", "control character in a subject",
        "control character in a text field", "filename", "message identifier"},
    "invalid domain": {"domain"},
    "domain longer than 253 characters": {"domain"},
    "invalid domain label": {"domain"},
    "invalid character in a domain label": {"domain"},
    "address has no @": {"address without @"},
    "local part must be 1 to 64 printable ASCII characters": {"local part"},
    "invalid header field name": {"header field name"},
    "build-message writes this header field itself": {"header field the library writes"},
    "this header field has another builder": {"structured field given to another builder"},
    "this header field takes one value": {"several values in a single-value field"},
    "invalid message identifier": {"message identifier"},
    "invalid media subtype": {"media subtype"},
    "invalid filename": {"filename"},
    "invalid content type": {"content type"},
    "a composite type cannot be base64-encoded": {"composite type"},
    "text attachment data is not UTF-8": {"text attachment not UTF-8"},
    "message contains a NUL octet": {"forwarded message"},
    "message has a line longer than 998 octets": {"forwarded message"},
    "a From field with several mailboxes needs a Sender field": {"several From mailboxes without Sender"},
    "zone offset is not a whole number of minutes": {"zone offset not whole minutes"},
}

SPEC_KINDS = {"text": "text", "address": "address", "message-ids": "message-id", "new-message-id": "message-id",
              "date": "date"}

MONTH_NAMES = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]
DAY_NAMES = ["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"]

REFUSED_HEADER_NAMES = ["X-" + "L" * 74, "X-Bad Name", "X-Bad:Name", "Content-Type", "mime-version", "Subjéct",
                        "X-\x7f"]

POISONS = ["\r\nBcc: evil@example.com", "\nBcc: evil@example.com", "\rBcc: evil@example.com",
           "\r\n\r\n--x\r\nContent-Type: text/html\r\n\r\n<script>", "\x00", "\x0b", "\x0c", "\x1c", "\x1b",
           "\x7f", "\x85", "\u2028", "\u2029", "\t", " ", "\"", "\\", "<", ">", ",", ";", ":", "=?", "?=",
           "--=_", "\ufeff", "\U000e0001"]

RESERVED_HEADER_NAMES = {"mime-version", "content-type", "content-transfer-encoding", "content-disposition"}
TSPECIALS = set('()<>@,;:\\"/[]?=')


def forbidden_control(s):
    return any((ord(c) < 32 and c != "\t") or ord(c) == 127 for c in s)


def token(s):
    return s != "" and all("!" <= c <= "~" and c not in TSPECIALS for c in s)


def random_chars(rng, n, alphabet):
    return "".join(rng.choice(alphabet) for _ in range(n))


def poisoned(rng, s):
    k = rng.randrange(len(s) + 1)
    return s[:k] + rng.choice(POISONS) + s[k:]


def maybe_poisoned(rng, s):
    return poisoned(rng, s) if rng.random() < 0.01 else s


def usually(rng, common, rare):
    return rng.choice(rare if rng.random() < 0.05 else common)


def random_subject(rng):
    if rng.random() < 0.2:
        return random_chars(rng, rng.randrange(0, 200), "abc XYZ\t=?_\"(),;:<>@é日\U0001F600\u00a0ü")
    words = [rng.choice(WORDS) for _ in range(rng.randrange(1, 25))]
    s = words[0]
    for w in words[1:]:
        s += rng.choice([" ", " ", " ", "  ", "\t", " \t "]) + w
    if rng.random() < 0.1:
        s = rng.choice([" ", "\t", "  "]) + s + rng.choice([" ", "\t", ""])
    return maybe_poisoned(rng, s)


def random_name(rng):
    if rng.random() < 0.6:
        name = rng.choice(NAMES)
    else:
        name = random_chars(rng, rng.randrange(0, 90), "abcXY .,;:()<>@\"\\'=?é日ü\U0001F600\t-_")
    return maybe_poisoned(rng, name) if name is not None else None


ACCEPTED_DOMAINS = [d for d, a in DOMAINS.items() if a is not None]
REFUSED_DOMAINS = [d for d, a in DOMAINS.items() if a is None]


def random_domain(rng):
    return rng.choice(REFUSED_DOMAINS if rng.random() < 0.01 else ACCEPTED_DOMAINS)


def random_address(rng):
    local = maybe_poisoned(rng, rng.choice(LOCAL_PARTS))
    return local + "@" + random_domain(rng)


def random_text(rng):
    if rng.random() < 0.3:
        return rng.choice(["", "hello", "hello\n", "a\r\nb\r\n", "a\rb", "\n\n", "From me\n.\n..x\n",
                           "--=_AAAAAAAAAAAAAAAAAAAAAAAA\n", "x" * 76, "x" * 75 + "\n", "x" * 1500,
                           "trailing \nspace\t\n", "=", "é" * 500, "a\x00b", "line\r\r\nx", " "])
    lines = []
    for _ in range(rng.randrange(0, 15)):
        n = rng.choice([0, 1, 10, 74, 75, 76, 77, 150, 1200, rng.randrange(0, 200)])
        lines.append(random_chars(rng, n, "abc xyz =\t.é日\U0001F600\r-"))
    return rng.choice(["\n", "\r\n"]).join(lines) + rng.choice(["", "\n", "\r\n", " ", "\t"])


def random_bytes(rng, n):
    return bytes(rng.randrange(256) for _ in range(n))


# The bounds of RFC 3629's UTF-8 grammar, where a decoder that accepts
# overlong forms, surrogates or code points past U+10FFFF goes wrong.
UTF_8_EDGE_BYTES = [0x00, 0x7F, 0x80, 0x8F, 0x90, 0x9F, 0xA0, 0xBF, 0xC0, 0xC1, 0xC2, 0xDF, 0xE0, 0xE1, 0xED,
                    0xEE, 0xEF, 0xF0, 0xF1, 0xF3, 0xF4, 0xF5, 0xF8, 0xFE, 0xFF]


def random_attachment_data(rng, content_type):
    r = rng.random()
    if content_type.lower().startswith("text/") and r < 0.93:
        text = random_text(rng).encode("utf-8")
        if r < 0.85:
            return text
        k = rng.randrange(len(text) + 1)
        return text[:k] + bytes(rng.choice(UTF_8_EDGE_BYTES) for _ in range(rng.randrange(1, 5))) + text[k:]
    return random_bytes(rng, rng.choice([0, 1, 2, 3, 57, 58, 1000, rng.randrange(0, 5000)]))


# The Gregorian calendar repeats every 400 years, which lets the weekday and
# month length of a year past datetime's 9999 come from datetime.
def gregorian_twin(year):
    return 2000 + year % 400


# Chez's dates hold zone offsets up to a day either way, and RFC 5322 section
# 3.3 takes years from 1900.
def random_date(rng):
    year = rng.randrange(1970, 2100) if rng.random() < 0.8 else rng.randrange(1901, 10000)
    if rng.random() < 0.01:
        year = rng.randrange(10000, 100000)
    month = rng.randrange(1, 13)
    twin = gregorian_twin(year)
    days = (datetime.date(twin + month // 12, month % 12 + 1, 1) - datetime.date(twin, month, 1)).days
    day = rng.randrange(1, days + 1)
    if rng.random() < 0.5:
        offset = rng.choice([0, 3600, -18000, 19800, -34200, 20700, 50400, -43200])
    else:
        offset = rng.randrange(-96, 97) * 900
    if rng.random() < 0.01:
        offset = rng.choice([86400, -86400])
    if rng.random() < 0.02:
        shift = rng.choice([1, 30, 59])
        offset = offset - shift if offset > 0 else offset + shift
    hour = rng.randrange(24)
    # The hour the clocks skip in the European Union and in the United States
    # since 2007, which a date built through the local zone's rules would
    # move.
    if rng.random() < 0.02:
        year, month, hour = rng.randrange(2007, 2100), 3, 2
        sundays = [d for d in range(1, 32) if datetime.date(year, 3, d).weekday() == 6]
        day = rng.choice([sundays[-1], sundays[1]])
    return [rng.randrange(1000000000), rng.randrange(60), rng.randrange(60), hour, day, month, year, offset]


# Chez's make-date normalizes its fields through the C library's mktime in
# the process's local zone, so a time in that zone's daylight-saving gap moves
# an hour; time-utc->date does not.
def date_fields_instant(fields):
    nanosecond, second, minute, hour, day, month, year, offset = fields
    twin = gregorian_twin(year)
    days = (datetime.date(twin, month, day) - datetime.date(1970, 1, 1)).days + (year - twin) // 400 * 146097
    return [nanosecond, days * 86400 + hour * 3600 + minute * 60 + second - offset, offset]


def date_fields_text(fields):
    _, second, minute, hour, day, month, year, offset = fields
    weekday = datetime.date(gregorian_twin(year), month, day).weekday()
    minutes = abs(offset) // 60
    return "%s, %02d %s %04d %02d:%02d:%02d %s%02d%02d" % (
        DAY_NAMES[weekday], day, MONTH_NAMES[month - 1], year, hour, minute, second, "-" if offset < 0 else "+",
        minutes // 60, minutes % 60)


def date_fields_datetime(fields):
    _, second, minute, hour, day, month, year, offset = fields
    if year > 9999 or abs(offset) >= 86400:
        return None
    return datetime.datetime(year, month, day, hour, minute, second,
                             tzinfo=datetime.timezone(datetime.timedelta(seconds=offset)))


def random_forwarded_message(rng, i):
    eol = rng.choice(["\n", "\r\n"])
    subject = rng.choice(["plain inner", "héllo raw UTF-8 Ünïcödé", "=?UTF-8?Q?encoded_inner?=", "日本語の件名"])
    lines = ["From: Old Sender <old@example.org>", "Subject: %s %d" % (subject, i),
             "Date: Mon, 1 Jan 2024 00:00:00 +0000"]
    if rng.random() < 0.3:
        lines.append("To: =?UTF-8?B?5bGx55Sw?= <yamada@example.jp>")
    body = rng.choice(["old body\nwith lines\n", "héllo\n", "", "--=_notreally\n", "x" * 998 + "\n",
                       "x" * 999 + "\n", "ends without newline", "nul \x00 inside\n"])
    return (eol.join(lines) + eol + eol + body.replace("\n", eol)).encode("utf-8")


def random_body(rng, depth, i):
    r = rng.random()
    if depth < 3 and r < 0.35:
        subtype = maybe_poisoned(rng, rng.choice(["mixed", "alternative", "related", "digest", "mixed"]))
        children = [random_body(rng, depth + 1, i) for _ in range(rng.randrange(1, 4))]
        return ([Symbol("multipart"), subtype, [c[0] for c in children]],
                ("multipart", subtype, [c[1] for c in children]))
    if r < 0.65:
        subtype = maybe_poisoned(rng, rng.choice(["plain", "html", "plain", "x-custom"]))
        text = random_text(rng)
        return [Symbol("text"), subtype, text], ("text", subtype, text)
    if r < 0.9:
        content_type = maybe_poisoned(rng, usually(rng, CONTENT_TYPES, REFUSED_CONTENT_TYPES))
        if rng.random() < 0.8:
            filename = maybe_poisoned(rng, rng.choice(FILENAMES))
        else:
            filename = random_chars(rng, rng.randrange(1, 120), "ab .;=\"'*%é日\U0001F600\\<>")
        data = random_attachment_data(rng, content_type)
        return ([Symbol("attachment"), content_type, filename, data],
                ("attachment", content_type, filename, data))
    if r < 0.95:
        message = random_forwarded_message(rng, i)
        filename = rng.choice([None, "forwarded.eml", "Fwd: héllo.eml"])
        if filename is not None:
            filename = maybe_poisoned(rng, filename)
        return [Symbol("message"), message, filename], ("message", message, filename)
    inner_spec, inner = random_case(rng, i, depth + 1, simple=True)
    return [Symbol("built"), inner_spec, "inner.eml"], ("built", inner, "inner.eml")


def random_mailboxes(rng, n):
    return [[random_name(rng), random_address(rng)] for _ in range(n)]


def random_case(rng, i, depth=0, simple=False):
    expected = {"headers": [], "kinds": [], "dates": [], "value-counts": []}
    headers = []

    def add(name, spec):
        headers.append(spec)
        expected["headers"].append(name)
        expected["kinds"].append((name, SPEC_KINDS[spec[0]]))
        if spec[0] in ("address", "message-ids"):
            expected["value-counts"].append((name, len(spec[2])))

    def value_count(name, most):
        if name.lower() in SINGLE_VALUE_HEADER_NAMES:
            return 2 if rng.random() < 0.1 else 1
        return rng.randrange(1, most + 1)

    # A name already in the case would be refused as a duplicate, hiding
    # whether the builder refuses it.
    def extra_name(common, kind):
        taken = {name.lower() for name in expected["headers"]}
        rare = [name for name in REFUSED_HEADER_NAMES + MISTYPED_HEADER_NAMES[kind] if name.lower() not in taken]
        common = [name for name in common if name.lower() not in taken]
        return usually(rng, common, rare)

    def add_date(name):
        fields = random_date(rng)
        expected["dates"].append((name, fields))
        add(name, [Symbol("date"), name, date_fields_instant(fields)])

    expected["from"] = random_mailboxes(rng, 2 if rng.random() < 0.05 else 1)
    add("From", [Symbol("address"), "From", expected["from"]])
    if (len(expected["from"]) > 1 and rng.random() < 0.5) or rng.random() < 0.1:
        expected["sender"] = random_mailboxes(rng, value_count("Sender", 1))
        add("Sender", [Symbol("address"), "Sender", expected["sender"]])
    for name in ["To", "Cc", "Reply-To"]:
        if rng.random() < 0.6:
            expected[name.lower()] = random_mailboxes(rng, rng.randrange(1, 6))
            add(name, [Symbol("address"), name, expected[name.lower()]])
    expected["subject"] = random_subject(rng)
    add("Subject", [Symbol("text"), "Subject", expected["subject"]])
    add_date("Date")
    expected["id-domain"] = random_domain(rng)
    if rng.random() < 0.01:
        add("Message-ID", [Symbol("message-ids"), "Message-ID", ["<a-%d@example.com>" % i, "<b-%d@example.com>" % i]])
    else:
        add("Message-ID", [Symbol("new-message-id"), "Message-ID", expected["id-domain"]])
    if rng.random() < 0.4:
        ids = ["<ref-%d-%d.%s@example.com>" % (i, k, "x" * rng.randrange(0, 40)) for k in range(rng.randrange(1, 15))]
        ids = [maybe_poisoned(rng, id) for id in ids]
        expected["references"] = ids
        add("References", [Symbol("message-ids"), "References", ids])
    if rng.random() < 0.3:
        name = extra_name(HEADER_NAMES, "text")
        expected["extra"] = (name, random_subject(rng))
        add(name, [Symbol("text"), name, expected["extra"][1]])
    if rng.random() < 0.2:
        add_date(extra_name(DATE_HEADER_NAMES, "date"))
    if rng.random() < 0.15:
        name = extra_name(ADDRESS_HEADER_NAMES, "address")
        expected["extra-address"] = (name, random_mailboxes(rng, value_count(name, 3)))
        add(name, [Symbol("address"), name, expected["extra-address"][1]])
    if rng.random() < 0.15:
        name = extra_name(MESSAGE_ID_HEADER_NAMES, "message-id")
        ids = ["<extra-%d-%d@example.com>" % (i, k) for k in range(value_count(name, 3))]
        expected["extra-ids"] = (name, ids)
        add(name, [Symbol("message-ids"), name, ids])
    if simple:
        text = random_text(rng)
        body = [Symbol("text"), "plain", text], ("text", "plain", text)
    else:
        body = random_body(rng, depth, i)
    expected["body"] = body[1]
    return [headers, body[0]], expected


def lf_to_crlf(b):
    return re.sub(rb"\r?\n", b"\r\n", b)


def normalized_forward(b):
    out = re.sub(rb"\r\n|\r|\n", b"\r\n", b)
    if out and not out.endswith(b"\r\n"):
        out += b"\r\n"
    return out


def trim(s):
    return s.strip(" \t")


def refusals(expected):
    reasons = []
    for name in expected["headers"]:
        if not (0 < len(name) <= 75 and all("!" <= c <= "~" and c != ":" for c in name)):
            reasons.append("header field name")
        if name.lower() in RESERVED_HEADER_NAMES:
            reasons.append("header field the library writes")
    for name, kind in expected["kinds"]:
        if HEADER_KINDS.get(name.lower(), kind) != kind:
            reasons.append("structured field given to another builder")
    for name, count in expected["value-counts"]:
        if name.lower() in SINGLE_VALUE_HEADER_NAMES and count > 1:
            reasons.append("several values in a single-value field")
    for _, fields in expected["dates"]:
        if fields[7] % 60 != 0:
            reasons.append("zone offset not whole minutes")
    mailboxes = [expected.get(field, []) for field in ["from", "sender", "to", "cc", "reply-to"]]
    if "extra-address" in expected:
        mailboxes.append(expected["extra-address"][1])
    for name, address in (mailbox for mailbox_list in mailboxes for mailbox in mailbox_list):
        if name is not None and forbidden_control(name):
            reasons.append("control character in a display name")
        if forbidden_control(address):
            reasons.append("control character in an address")
        local, at, domain = address.rpartition("@")
        if not at:
            reasons.append("address without @")
            continue
        if not (1 <= len(local) <= 64 and all(" " <= c <= "~" for c in local)):
            reasons.append("local part")
        if DOMAINS[domain] is None:
            reasons.append("domain")
    if DOMAINS[expected["id-domain"]] is None:
        reasons.append("domain")
    if len(expected["from"]) > 1 and "sender" not in expected:
        reasons.append("several From mailboxes without Sender")
    if forbidden_control(expected["subject"]):
        reasons.append("control character in a subject")
    if "extra" in expected and forbidden_control(expected["extra"][1]):
        reasons.append("control character in a text field")
    for id in expected.get("references", []):
        if not re.fullmatch(r"<[!-;=?-~]+>", id):
            reasons.append("message identifier")
    return reasons + body_refusals(expected["body"])


def body_refusals(body):
    kind = body[0]
    reasons = []
    if kind == "multipart":
        if not token(body[1]):
            reasons.append("media subtype")
        for child in body[2]:
            reasons += body_refusals(child)
    elif kind == "text":
        if not token(body[1]):
            reasons.append("media subtype")
    elif kind == "attachment":
        parts = body[1].split("/")
        if len(parts) != 2 or not all(token(p) for p in parts):
            reasons.append("content type")
        elif parts[0].lower() == "multipart" or body[1].lower() in (
                "message/rfc822", "message/partial", "message/external-body"):
            reasons.append("composite type")
        if body[2] == "" or forbidden_control(body[2]) or "\t" in body[2]:
            reasons.append("filename")
        if parts[0].lower() == "text":
            try:
                body[3].decode("utf-8")
            except UnicodeDecodeError:
                reasons.append("text attachment not UTF-8")
    elif kind == "message":
        message = normalized_forward(body[1])
        if b"\x00" in message or any(len(line) > 998 for line in message.split(b"\r\n")):
            reasons.append("forwarded message")
        if body[2] is not None and (forbidden_control(body[2]) or "\t" in body[2]):
            reasons.append("filename")
    elif kind == "built":
        reasons += refusals(body[1])
    return reasons


DOT_ATOM_TEXT = r"[A-Za-z0-9!#$%&'*+\-/=?^_`{|}~]+(?:\.[A-Za-z0-9!#$%&'*+\-/=?^_`{|}~]+)*"
RFC_5322_MSG_ID = re.compile(r"<%s@(?:%s|\[[!-Z^-~]*\])>" % (DOT_ATOM_TEXT, DOT_ATOM_TEXT))

ENCODED_WORD = re.compile(rb"=\?([^?\s]+)\?([QqBb])\?([^?\s]*)\?=")
ADDRESS_FIELDS = {b"from", b"sender", b"to", b"cc", b"reply-to"}


class Run:
    def __init__(self):
        self.counts = collections.Counter()
        self.examples = collections.defaultdict(list)
        self.failed = False

    def note(self, kind, label, detail, intended=False):
        key = ("intended: " if intended else "FAIL: ") + kind
        self.failed = self.failed or not intended
        self.counts[key] += 1
        if len(self.examples[key]) < 5:
            self.examples[key].append("%s: %s" % (label, detail))

    def fail(self, kind, label, detail=""):
        self.note(kind, label, detail)

    def intended(self, kind, label, detail):
        assert kind in INTENDED
        self.note(kind, label, detail, intended=True)


# Found from the bytes rather than through Python's parser, so that the
# checks on the wire do not depend on the reader under test.
def entity_header_blocks(raw, body, blocks, label, run):
    head, separator, rest = raw.partition(b"\r\n\r\n")
    if not separator:
        if raw.endswith(b"\r\n"):
            head, rest = raw[:-2], b""
        else:
            run.fail("wire: entity without an empty line after its header", label)
            return
    blocks.append(head)
    kind = body[0]
    if kind == "multipart":
        unfolded = re.sub(rb"\r\n[ \t]", b" ", head)
        m = re.search(rb'boundary="([^"]+)"', unfolded)
        if not m:
            run.fail("wire: multipart without a boundary", label)
            return
        delimiter = b"--" + m.group(1)
        if not rest.startswith(delimiter + b"\r\n"):
            run.fail("wire: multipart body does not start with its delimiter", label)
            return
        pieces = rest[len(delimiter) + 2:].split(b"\r\n" + delimiter)
        if pieces[-1] != b"--\r\n":
            run.fail("wire: multipart does not end with its close delimiter", label, repr(pieces[-1][:40]))
            return
        parts = [pieces[0]] + [p[2:] if p.startswith(b"\r\n") else None for p in pieces[1:-1]]
        if any(p is None for p in parts) or len(parts) != len(body[2]):
            run.fail("wire: multipart parts", label, "%d parts for %d" % (len(parts), len(body[2])))
            return
        for part, child in zip(parts, body[2]):
            entity_header_blocks(part, child, blocks, label, run)
    elif kind == "built":
        entity_header_blocks(rest, body[1]["body"], blocks, label, run)


def check_wire(raw, expected, label, run):
    if re.search(rb"\r(?!\n)|(?<!\r)\n", raw):
        run.fail("wire: bare CR or LF", label)
    for line in raw.split(b"\r\n"):
        if len(line) > 998:
            run.fail("wire: line over 998 octets", label, str(len(line)))
    blocks = []
    entity_header_blocks(raw, expected["body"], blocks, label, run)
    for block in blocks:
        fields = []
        for line in block.split(b"\r\n"):
            if line[:1] in (b" ", b"\t") and fields:
                fields[-1].append(line)
            else:
                fields.append([line])
        for field in fields:
            name = field[0].split(b":", 1)[0].lower()
            for line in field:
                if any(b > 127 for b in line):
                    run.fail("wire: 8-bit octet in a header field", label, repr(line[:80]))
                if len(line) > 76 and (ENCODED_WORD.search(line) or
                                       not re.fullmatch(rb'[ \t](?:[^ \t"]|"(?:[^"\\]|\\.)*")+', line)):
                    run.fail("wire: header line over 76 that could have been folded", label, repr(line[:100]))
                for m in ENCODED_WORD.finditer(line):
                    if len(m.group(0)) > 75:
                        run.fail("wire: encoded word over 75 characters", label, m.group(0))
                    start, end = m.span()
                    if (start > 0 and line[start - 1:start] not in b" \t") or \
                            (end < len(line) and line[end:end + 1] not in b" \t"):
                        run.fail("wire: encoded word not delimited by white space", label, repr(line[:100]))
                    if name in ADDRESS_FIELDS and m.group(2) in b"Qq" and \
                            not re.fullmatch(rb"[A-Za-z0-9!*+\-/=_]*", m.group(3)):
                        run.fail("wire: Q word in a phrase outside RFC 2047 5(3)", label, m.group(0))
            joined = b"".join(field)
            for quoted in re.finditer(rb'"(?:[^"\\]|\\.)*"', joined):
                local_part = joined[quoted.end():quoted.end() + 1] == b"@"
                if b"=?" in quoted.group(0) and not local_part and \
                        (name in ADDRESS_FIELDS or name == b"content-disposition"):
                    run.fail("wire: =? inside a quoted string", label, repr(quoted.group(0)[:80]))
                if b"\\" in quoted.group(0) and name == b"content-disposition":
                    run.fail("wire: quoted-pair in a filename", label, repr(quoted.group(0)[:80]))
            if name == b"content-disposition" and re.search(rb"filename=[^\"][^;]*['*%]", joined):
                run.fail("wire: token filename with ' * or %", label, repr(joined[:80]))


def check_value(got, want, legacy_value, kind, label, run):
    if got == want:
        return True
    if sys.version_info < (3, 13) and legacy_value is not None and legacy_value.startswith("\r\n") \
            and got.lstrip(" \t") == want:
        run.intended("white space of a fold after the colon kept", label, repr(got[:60]))
        return True
    run.fail(kind, label, "%r for %r" % (got, want))
    return False


def legacy_text(value):
    return str(make_header(decode_header(value)))


def check_mailboxes(message, legacy, field, mailboxes, label, run):
    header = message[field]
    if header is None:
        run.fail("python: missing " + field, label)
        return
    for defect in header.defects:
        run.fail("python: %s defect %s" % (field, type(defect).__name__), label, str(defect)[:120])
    addresses = header.addresses
    if len(addresses) != len(mailboxes):
        run.fail("python: %s mailbox count" % field, label, "%d for %d" % (len(addresses), len(mailboxes)))
        return
    legacy_field = legacy_text(legacy[field])
    for got, (name, address) in zip(addresses, mailboxes):
        want = trim(name or "")
        if got.display_name != want:
            exact_in_legacy = legacy_field is not None and want in legacy_field
            if exact_in_legacy and re.sub(r"\s+", " ", got.display_name) == re.sub(r"\s+", " ", want):
                run.intended("display name white space collapsed", label, "%r for %r" % (got.display_name, want))
            elif exact_in_legacy and re.sub(r"\s+", "", got.display_name) == re.sub(r"\s+", "", want):
                run.intended("display name split at an encoded-word boundary", label,
                             "%r for %r" % (got.display_name, want))
            else:
                run.fail("python: display name", label, "%r for %r" % (got.display_name, want))
        local, _, domain = address.rpartition("@")
        if got.username != local:
            run.fail("python: local part", label, "%r for %r" % (got.username, local))
        if got.domain != DOMAINS[domain]:
            run.fail("python: domain", label, "%r for %r from %r" % (got.domain, DOMAINS[domain], domain))


def python_tree(part, legacy):
    if part.get_content_maintype() == "multipart" and part.is_multipart():
        return ("multipart", part.get_content_subtype(),
                [python_tree(p, l) for p, l in zip(part.iter_parts(), legacy.get_payload())])
    return ("leaf", part, legacy)


def check_body(body, tree, label, run):
    kind = body[0]
    if kind == "multipart":
        if tree[0] != "multipart" or tree[1] != body[1].lower() or len(tree[2]) != len(body[2]):
            run.fail("python: multipart structure", label, "%r for %r" % (tree[:2], body[:2]))
            return
        for child, subtree in zip(body[2], tree[2]):
            check_body(child, subtree, label, run)
        return
    if tree[0] != "leaf":
        run.fail("python: leaf read as multipart", label, repr(body[:2]))
        return
    part, legacy = tree[1], tree[2]
    for defect in part.defects:
        run.fail("python: part defect " + type(defect).__name__, label, str(defect)[:100])
    if kind == "text":
        if part.get_content_type() != "text/" + body[1].lower():
            run.fail("python: text type", label, part.get_content_type())
        if part.get_payload(decode=True) != lf_to_crlf(body[2].encode()):
            run.fail("python: text body", label, repr(body[2][:60]))
        if part.get_content_charset() != "utf-8":
            run.fail("python: text charset", label, str(part.get_content_charset()))
    elif kind == "attachment":
        if part.get_content_type() != body[1].lower():
            run.fail("python: attachment type", label, part.get_content_type())
        filename = part.get_filename()
        if filename != body[2]:
            if filename == email.utils.unquote(body[2]).strip():
                run.intended("filename stripped or unquoted", label, "%r for %r" % (filename, body[2]))
            else:
                run.fail("python: filename", label, "%r for %r: %s" % (filename, body[2], part["Content-Disposition"]))
        if part.get_content_maintype() == "message":
            if base64.b64decode(legacy.get_payload(0).get_payload()) == body[3]:
                run.intended("message/global read as a message without decoding", label, body[1])
            else:
                run.fail("python: attachment bytes", label, "%d bytes of %s" % (len(body[3]), body[1]))
        elif part.get_payload(decode=True) != body[3]:
            run.fail("python: attachment bytes", label, "%d bytes" % len(body[3]))
        params = [(k.lower(), v.lower()) for k, v in part.get_params()[1:]]
        if part.get_content_maintype() == "text":
            text = body[3].decode("utf-8")
            reference = EmailMessage()
            reference.set_content(text, subtype=part.get_content_subtype())
            if params != [(k.lower(), v.lower()) for k, v in reference.get_params()[1:]]:
                run.fail("python: text attachment parameters", label, "%r for %r" % (params, reference.get_params()))
            if part.get_content() != text:
                run.fail("python: text attachment content", label, "%d bytes" % len(body[3]))
            run.counts["checked: text attachment"] += 1
        elif params:
            run.fail("python: attachment parameters", label, repr(params))
    elif kind in ("message", "built"):
        if part.get_content_type() != "message/rfc822":
            run.fail("python: forwarded type", label, part.get_content_type())
            return
        if part.get_filename() != body[2]:
            run.fail("python: forwarded filename", label, "%r for %r" % (part.get_filename(), body[2]))
        inner = part.get_content()
        if kind == "message":
            want = email.message_from_bytes(normalized_forward(body[1]), policy=email.policy.default)
            if str(inner["Subject"]) != str(want["Subject"]):
                run.fail("python: forwarded subject", label, "%r for %r" % (str(inner["Subject"]), str(want["Subject"])))
            if inner.get_payload(decode=True) != want.get_payload(decode=True):
                run.fail("python: forwarded body", label)
        else:
            check_message(inner, legacy.get_payload(0), body[1], label + " (forwarded)", run)


def check_message(message, legacy, expected, label, run):
    for defect in message.defects:
        run.fail("python: message defect " + type(defect).__name__, label, str(defect)[:100])
    names = [k for k in message.keys()]
    want_names = expected["headers"] + ["MIME-Version", "Content-Type"]
    if [n.lower() for n in names[:len(want_names)]] != [n.lower() for n in want_names]:
        run.fail("python: header field names", label, "%r for %r" % (names, want_names))
    subject = message["Subject"]
    check_value(str(subject), trim(expected["subject"]), legacy["Subject"], "python: subject", label, run)
    for defect in subject.defects:
        run.fail("python: subject defect " + type(defect).__name__, label, str(defect)[:100])
    for field in ["from", "sender", "to", "cc", "reply-to"]:
        if field in expected:
            check_mailboxes(message, legacy, field, expected[field], label, run)
    if "extra-address" in expected:
        check_mailboxes(message, legacy, expected["extra-address"][0].lower(), expected["extra-address"][1], label, run)
    if "extra-ids" in expected:
        name, ids = expected["extra-ids"]
        if legacy[name].split() != ids:
            run.fail("python: message identifiers", label, "%r for %r" % (legacy[name], ids))
        elif str(message[name]).split() != ids:
            run.fail("python: message identifiers", label, "%r for %r" % (str(message[name]), ids))
    if "extra" in expected:
        name, text = expected["extra"]
        check_value(str(message[name]), trim(text), legacy[name], "python: text field", label, run)
    message_id = str(message["Message-ID"])
    if not re.fullmatch(r"<[0-9a-z]+\.[0-9a-z]+@%s>" % re.escape(DOMAINS[expected["id-domain"]]),
                        message_id.lstrip(" \t")):
        run.fail("python: Message-ID", label, message_id)
    else:
        check_value(message_id, message_id.lstrip(" \t"), legacy["Message-ID"], "python: Message-ID", label, run)
    if "references" in expected and str(message["References"]).split() != expected["references"]:
        exact = legacy["References"].split() == expected["references"]
        if exact and not all(RFC_5322_MSG_ID.fullmatch(id) for id in expected["references"]):
            run.intended("identifier outside RFC 5322 rewritten", label, str(message["References"])[:80])
        else:
            run.fail("python: References", label, str(message["References"])[:80])
    for name, fields in expected["dates"]:
        check_date(message, legacy, name, fields, label, run)
    check_body(expected["body"], python_tree(message, legacy), label, run)


def check_date(message, legacy, name, fields, label, run):
    want = date_fields_datetime(fields)
    text = date_fields_text(fields)
    if want is not None and email.utils.format_datetime(want) != text:
        run.fail("python: date text differs from format_datetime", label, "%r for %r" % (text, want))
    wire = re.sub(r"\r?\n", "", legacy[name]).strip(" \t")
    if wire != text:
        run.fail("wire: date", label, "%r for %r" % (wire, text))
    try:
        header = message[name]
        defects = header.defects
        # email.headerregistry types only Date and Resent-Date as dates.
        got = header.datetime if hasattr(header, "datetime") else email.utils.parsedate_to_datetime(str(header))
    except ValueError as e:
        got, defects = None, [e]
    if want is None:
        parsed = email.utils.parsedate_tz(wire)
        _, second, minute, hour, day, month, year, offset = fields
        if got is None and parsed is not None and \
                parsed[:6] + parsed[9:] == (year, month, day, hour, minute, second, offset):
            run.intended("date outside Python's datetime", label, wire)
        else:
            run.fail("python: date", label, "%r read as %r and %r" % (wire, got, parsed))
        return
    for defect in defects:
        run.fail("python: date defect " + type(defect).__name__, label, str(defect)[:100])
    if got != want or got.utcoffset() != want.utcoffset():
        run.fail("python: date", label, "%r for %r" % (got, want))
    run.counts["checked: date field"] += 1


def read_results(path):
    with open(path, "rb") as f:
        data = f.read()
    results, i = [], 0
    while i < len(data):
        end = data.index(b"\n", i)
        kind, length = data[i:end].decode().split(" ")
        start = end + 1
        results.append((kind, data[start:start + int(length)]))
        i = start + int(length)
    return results


def main():
    scheme, libdirs = sys.argv[1], sys.argv[2]
    count = int(sys.argv[3]) if len(sys.argv) > 3 else 4000
    seed = int(sys.argv[4]) if len(sys.argv) > 4 else 5322
    rng = random.Random(seed)
    cases = [random_case(rng, i) for i in range(count)]
    with tempfile.TemporaryDirectory() as directory:
        cases_file = os.path.join(directory, "cases.scm")
        results_file = os.path.join(directory, "results")
        with open(cases_file, "w", encoding="ascii") as f:
            f.write(scheme_datum([spec for spec, _ in cases]))
        subprocess.run([scheme, "-q", "--libdirs", libdirs, "--script", os.path.join(HERE, "build-cases.ss"),
                        cases_file, results_file], check=True)
        results = read_results(results_file)
    if len(results) != count:
        sys.exit("build-cases.ss wrote %d results for %d cases" % (len(results), count))
    run = Run()
    built = 0
    for i, ((_, expected), (kind, data)) in enumerate(zip(cases, results)):
        label = "case %d" % i
        reasons = refusals(expected)
        if kind == "err":
            text = data.decode("utf-8", "replace")
            if not reasons:
                run.fail("refused a case that should build", label, text[:200])
            elif not text.startswith("invalid|"):
                run.fail("refused with a condition other than &invalid-mime-value", label, text[:200])
            else:
                given = MESSAGE_REASONS.get(text.split("|")[1], set()) & set(reasons)
                if given:
                    run.counts["refused: " + sorted(given)[0]] += 1
                else:
                    run.fail("refused for a reason the harness did not predict", label,
                             "%s for %s" % (text[:200], reasons))
            continue
        if reasons:
            run.fail("built a case that should be refused (%s)" % reasons[0], label)
            continue
        built += 1
        check_wire(data, expected, label, run)
        try:
            check_message(email.message_from_bytes(data, policy=email.policy.default),
                          email.message_from_bytes(data, policy=email.policy.compat32), expected, label, run)
        except Exception as e:
            run.fail("python: exception " + type(e).__name__, label, str(e)[:150])
    print("Python %s; seed %d; %d cases, %d built" % (sys.version.split()[0], seed, count, built))
    for key in sorted(run.counts):
        print("%6d  %s" % (run.counts[key], key))
        for example in run.examples[key]:
            print("          " + example[:300])
    for kind, reason in INTENDED.items():
        print("intended: %s: %s" % (kind, reason))
    sys.exit(1 if run.failed else 0)


if __name__ == "__main__":
    main()
