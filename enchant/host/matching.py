"""Local keyboard filtering for the GTK picker; indices always refer to source rows."""

from itertools import product
import re

HOME = "asdfghjkl"


def shortcuts(count, fixed=None):
    if not count:
        return []
    assigned, used, prefixes = {}, set(), set()

    def conflicts(code):
        return code in prefixes or any(
            code[:n] in used for n in range(1, len(code) + 1)
        )

    for pos, code in enumerate(fixed or []):
        code = code.lower()
        if code and not conflicts(code):
            assigned[pos] = code
            used.add(code)
            prefixes.update(code[:n] for n in range(1, len(code) + 1))
    letters = HOME
    if all(c in used for c in letters):
        letters = "".join(
            c for c in "abcdefghijklmnopqrstuvwxyz0123456789" if c not in used
        )
    needed = count - len(assigned)
    if not needed:
        return [assigned[i] for i in range(count)]
    for width in range(1, 6):
        available = []
        if len(letters) ** width < needed and width < 5:
            continue
        for chars in product(letters, repeat=width):
            code = "".join(chars)
            if not used or not conflicts(code):
                available.append(code)
                if len(available) == needed:
                    break
        if len(available) == needed:
            break
    pool = iter(available)
    return [assigned[i] if i in assigned else next(pool, "") for i in range(count)]


def fuzzy(token, word):
    if word.startswith(token):
        return 61 + len(token) * 22 + 8 * sum(ch in "-_." for ch in token[:-1])
    prev, score = -1, 0
    for ch in token:
        pos = word.find(ch, prev + 1)
        if pos < 0:
            return None
        score += 10 + (8 if not pos or word[pos - 1] in "-_." else 0)
        if prev >= 0:
            score += 12 if pos == prev + 1 else -min(8, pos - prev)
        prev = pos
    return score


def prepare(text):
    text = text.casefold()
    words = re.findall(r"[^\s_:/›()\[\],]+", text)
    return text, words, "".join(word[0] for word in words), set(text)


def rank(index, query, details, fixed, limit=80, ranking=None):
    query = query.strip().casefold()
    tokens = query.split()
    wifi = any(token.replace("-", "") == "wifi" for token in tokens)
    required = set("".join(tokens))
    results = []
    for i, (text, words, initials, chars) in enumerate(index):
        exact = bool(fixed and fixed[i] == query)
        if not exact and not required <= chars:
            continue
        title = details[i][1].casefold() if details else text
        score = 0
        for token in () if exact else tokens:
            # A literal SSID or window title can span token boundaries (e.g. _ or /).
            best = 10 * len(token) if token in text else -10000
            for n, word in enumerate(words):
                value = fuzzy(token, word)
                if value is not None:
                    best = max(best, value - min(10, n))
            if len(token) > 1:
                value = fuzzy(token, initials)
                if value is not None:
                    best = max(best, value - 15)
            if best == -10000:
                break
            score += best + (20 if token in text else 0)
        else:
            section, app = details[i][5:7] if details else (0, False)
            window, live, order, uses, network = (
                ranking[i] if ranking else (False, False, 0, 0, None)
            )
            results.append(
                (
                    not exact,
                    not (wifi and network),
                    not window,
                    not live,
                    app,
                    section,
                    not bool(network),
                    network != "connected",
                    order,
                    2
                    if not query
                    else 0
                    if title == query
                    else 1
                    if title.startswith(query)
                    else 2,
                    -score - 4 * uses,
                    i,
                )
            )
    return [row[-1] for row in sorted(results)[:limit]]
