"""Mock LM Studio-style server for testing llmcategorize without a GPU.

Implements /v1/chat/completions (json_schema / json_object / tool / prompt modes,
logprobs, image inputs, batch results), /v1/embeddings, /api/v1/models,
/stats and /reset. Answers are generated from the requested JSON schema,
deterministically from (user text, model, seed) with keyword heuristics so
ensembles and evaluations behave sensibly.

Special model names:
  error500   always HTTP 500            noschema   rejects response_format json_schema
  flaky      429 (Retry-After: 1) on the first attempt for each request
  thinker    wraps the JSON in <think>...</think> text
  trunc      finish_reason=length unless max_tokens >= 2000
  dropper    in batches, never returns item "3"; invalid label for text containing FAILME
  *vision*   accepts images (reads the first pixel of PNGs); other models return 400 for images
Usage: python3 mock_server.py PORT [SLOTS] [DELAY]
"""
import base64, hashlib, json, math, re, sys, threading, time, zlib
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

STATE = {"requests": 0, "in_flight": 0, "max_in_flight": 0, "seen": set(), "models": {}}
LOCK = threading.Lock()
SLOTS = threading.Semaphore(int(sys.argv[2]) if len(sys.argv) > 2 else 4)
DELAY = float(sys.argv[3]) if len(sys.argv) > 3 else 0.03
KEYWORDS = {"instructor": "Engaging instructors", "engag": "Engaging instructors", "long": "Session too long",
            "practice": "Want more practice", "hands-on": "Want more practice", "food": "Food and logistics",
            "parking": "Food and logistics"}


def h(*parts):
    return int(hashlib.md5("|".join(map(str, parts)).encode()).hexdigest(), 16)


def png_first_pixel(b64):
    raw = base64.b64decode(b64)
    pos, idat = 8, b""
    while pos < len(raw):
        ln = int.from_bytes(raw[pos:pos + 4], "big"); typ = raw[pos + 4:pos + 8]
        if typ == b"IDAT": idat += raw[pos + 8:pos + 8 + ln]
        pos += 12 + ln
    d = zlib.decompress(idat)
    r, g, b = d[1], d[2], d[3]
    if r > max(g, b) + 50: return "red"
    if b > max(r, g) + 50: return "blue"
    if g > max(r, b) + 50: return "green"
    return "white" if min(r, g, b) > 200 else "black"


def find_schema(req, system):
    rf = req.get("response_format") or {}
    if rf.get("type") == "json_schema": return rf["json_schema"]["schema"], "json_schema"
    if req.get("tools"): return req["tools"][0]["function"]["parameters"], "tool"
    m = re.search(r"schema[^\n]*:\n(\{.*\})\s*$", system, re.S)
    if m:
        try: return json.loads(m.group(1)), "prompt"
        except Exception: pass
    return None, "none"


def gen(schema, key, ctx, path=""):
    t = schema.get("type")
    if "enum" in schema:
        opts = schema["enum"]
        low = ctx["text"].lower()
        if ctx.get("color") and ctx["color"] in opts: return ctx["color"]
        hits = [o for o in opts if isinstance(o, str) and len(o) > 2 and o.lower() in low]
        r = h(ctx["text"], ctx["model"], ctx["seed"], path) % 100
        if "FAILME" in ctx["text"] and ctx["model"] == "dropper": return "NOT_A_LABEL"
        if hits and r < 80: return hits[0]
        return opts[h(ctx["text"], ctx["model"], ctx["seed"], path, "x") % len(opts)]
    if t == "object":
        props = schema.get("properties", {})
        return {k: gen(v, key if k == "present" else k, ctx, path + "/" + k) for k, v in props.items()}
    if t == "array":
        if key == "example_ids":
            ids = ctx["ids"]
            return ids[:3] if ids else []
        if key in ("candidate_ids", "discarded_ids"): return []
        return ["item a", "item b"] if h(ctx["text"], path) % 2 else ["item a"]
    if t == "boolean":
        words = [w for w in re.split(r"_", key) if len(w) > 3]
        present = any(w[:6] in ctx["text"].lower() for w in words)
        flip = h(ctx["text"], ctx["model"], ctx["seed"], key) % 10 == 0
        return present != flip
    if t in ("number", "integer"):
        v = 0.55 + (h(ctx["text"], ctx["model"], ctx["seed"], key) % 40) / 100
        return round(v, 2) if t == "number" else int(v * 10)
    if key == "reasoning": return "mock reasoning about the item"
    if key == "evidence": return ctx["text"][:30]
    return "mock " + key


def map_themes(ctx):
    found = {}
    for line in ctx["text"].split("\n"):
        m = re.match(r"\[(R\d+)\]\s*(.*)", line)
        if not m: continue
        for kw, theme in KEYWORDS.items():
            if kw in m.group(2).lower(): found.setdefault(theme, []).append(m.group(1))
    out = []
    for theme, ids in found.items():
        name = theme if h(theme, ctx["seed"]) % 3 else theme.lower()  # vary wording across passes
        out.append({"name": name, "definition": "Responses about " + theme.lower(), "example_ids": ids[:4]})
    out.append({"name": "Hallucinated theme", "definition": "made up", "example_ids": ["R999"]})
    return {"themes": out}


def merge_themes(ctx, valence=False):
    groups = {}
    for line in ctx["text"].split("\n"):
        m = re.match(r"([CTK]\d+): (.*?) - (.*)", line)
        if m: groups.setdefault(m.group(2).strip().lower(), []).append(m.group(1))
    themes = [{"name": n.capitalize(), "definition": "Merged theme about " + n, "include": "mentions " + n,
               "exclude": "other topics", "candidate_ids": ids} for n, ids in groups.items()]
    return {"themes": themes, "discarded_ids": []}


def logprob_tokens(content, schema):
    toks = []
    m = re.search(r'"(label|rating)"\s*:\s*"([^"]*)"', content)
    enum = []
    if schema:
        for k in ("label", "rating"):
            if k in schema.get("properties", {}): enum = schema["properties"][k].get("enum", [])
    cuts = [0, len(content)]
    if m: cuts += [m.start(2), m.end(2)]
    cuts = sorted(set(cuts))
    for a, b in zip(cuts, cuts[1:]):
        seg = content[a:b]
        is_label = m and a == m.start(2)
        if is_label:
            first, rest = seg[:3], seg[3:]
            alts = [{"token": first, "logprob": math.log(0.7)}]
            for o in [e for e in enum if e != m.group(2)][:2]:
                alts.append({"token": o[:3], "logprob": math.log(0.15)})
            toks.append({"token": first, "logprob": math.log(0.7), "top_logprobs": alts})
            for i in range(0, len(rest), 4): toks.append({"token": rest[i:i + 4], "logprob": -0.01, "top_logprobs": []})
        else:
            for i in range(0, len(seg), 4):
                t = seg[i:i + 4]
                tl = []
                if t.startswith("true") or t.startswith("fals"):
                    tl = [{"token": "true", "logprob": math.log(0.8 if t.startswith("true") else 0.2)},
                          {"token": "false", "logprob": math.log(0.2 if t.startswith("true") else 0.8)}]
                toks.append({"token": t, "logprob": -0.05, "top_logprobs": tl})
    return toks


class H(BaseHTTPRequestHandler):
    def log_message(self, *a): pass

    def send(self, code, obj, headers=None):
        body = json.dumps(obj).encode()
        self.send_response(code)
        self.send_header("Content-Type", "application/json")
        for k, v in (headers or {}).items(): self.send_header(k, v)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers(); self.wfile.write(body)

    def do_GET(self):
        if self.path.startswith("/api/v1/models"):
            names = ["mock-a", "mock-b", "mock-c", "mock-vision", "dropper", "flaky", "thinker", "trunc", "noschema", "error500"]
            models = [{"type": "llm", "key": n, "display_name": n, "size_bytes": 5_000_000_000, "params_string": "8B",
                       "loaded_instances": [{"id": n, "config": {"context_length": 8192, "parallel": 4}}],
                       "max_context_length": 32768, "format": "gguf",
                       "capabilities": {"vision": "vision" in n, "trained_for_tool_use": True}} for n in names]
            models.append({"type": "embedding", "key": "mock-embed", "loaded_instances": [{"id": "mock-embed", "config": {"context_length": 2048}}],
                           "size_bytes": 80_000_000, "max_context_length": 2048, "format": "gguf"})
            return self.send(200, {"models": models})
        if self.path.startswith("/v1/models"):
            return self.send(200, {"data": [{"id": "mock-a"}]})
        if self.path.startswith("/stats"):
            with LOCK: return self.send(200, {"requests": STATE["requests"], "max_in_flight": STATE["max_in_flight"],
                                              "models": STATE["models"]})
        self.send(404, {"error": "not found"})

    def do_POST(self):
        n = int(self.headers.get("Content-Length", 0))
        req = json.loads(self.rfile.read(n) or b"{}")
        if self.path.startswith("/reset"):
            with LOCK:
                STATE.update(requests=0, max_in_flight=0, models={}); STATE["seen"] = set()
            return self.send(200, {"ok": True})
        if self.path.startswith("/v1/embeddings"):
            data = []
            for i, txt in enumerate(req.get("input", [])):
                v = [0.0] * 64
                for w in re.findall(r"[a-z]+", txt.lower()):
                    if len(w) > 3: v[h(w) % 64] += 1.0
                nrm = math.sqrt(sum(x * x for x in v)) or 1.0
                data.append({"index": i, "embedding": [x / nrm for x in v]})
            return self.send(200, {"data": data})
        with LOCK:
            STATE["requests"] += 1; STATE["in_flight"] += 1
            STATE["max_in_flight"] = max(STATE["max_in_flight"], STATE["in_flight"])
            mdl = req.get("model", "")
            STATE["models"][mdl] = STATE["models"].get(mdl, 0) + 1
        try:
            with SLOTS:
                time.sleep(DELAY)
                self.chat(req)
        finally:
            with LOCK: STATE["in_flight"] -= 1

    def chat(self, req):
        model = req.get("model", ""); seed = req.get("seed")
        msgs = req.get("messages", [])
        system = next((m["content"] for m in msgs if m["role"] == "system"), "")
        user_parts, color = [], None
        last_user = [m for m in msgs if m["role"] == "user"][-1]
        content = last_user["content"]
        if isinstance(content, list):
            for p in content:
                if p.get("type") == "text": user_parts.append(p["text"])
                if p.get("type") == "image_url":
                    if "vision" not in model:
                        return self.send(400, {"error": {"message": "Model does not support images (no mmproj loaded)"}})
                    color = png_first_pixel(p["image_url"]["url"].split(",", 1)[1])
        else:
            user_parts.append(content)
        text = "\n".join(user_parts)
        if model == "error500": return self.send(500, {"error": "boom"})
        schema, mode = find_schema(req, system)
        if model == "noschema" and mode == "json_schema":
            return self.send(400, {"error": {"message": "response_format json_schema is not supported"}})
        key = hashlib.md5(json.dumps(req, sort_keys=True).encode()).hexdigest()
        if model == "flaky":
            with LOCK:
                first = key not in STATE["seen"]; STATE["seen"].add(key)
            if first: return self.send(429, {"error": {"message": "rate limited"}}, {"Retry-After": "1"})
        ctx = {"text": text, "model": model, "seed": seed, "color": color,
               "ids": re.findall(r"\[(R\d+)\]", text)}
        if schema is None:
            obj = {"label": "yes"}
        elif "results" in schema.get("properties", {}):
            item_schema = schema["properties"]["results"]["items"]
            items = re.findall(r'<item id="(.*?)">\n(.*?)\n</item>', text, re.S)
            res = []
            for iid, itxt in items:
                if model == "dropper" and iid == "3": continue
                c2 = dict(ctx, text=itxt)
                o = gen(item_schema, "", c2); o["id"] = iid; res.append(o)
            obj = {"results": res}
        elif "themes" in schema.get("properties", {}) and "example_ids" in json.dumps(schema):
            obj = map_themes(ctx)
        elif "themes" in schema.get("properties", {}) and "candidate_ids" in json.dumps(schema):
            obj = merge_themes(ctx)
        else:
            obj = gen(schema, "", ctx)
        out = json.dumps(obj)
        finish = "stop"
        if model == "trunc" and (req.get("max_tokens") or 0) < 2000:
            out, finish = out[: len(out) // 2], "length"
        if model == "thinker": out = "<think>Let me think about the categories.</think>\n" + out
        msg = {"role": "assistant", "content": out}
        if mode == "tool":
            msg = {"role": "assistant", "content": None, "tool_calls": [{"id": "c1", "type": "function",
                   "function": {"name": "record_result", "arguments": out}}]}
        choice = {"index": 0, "message": msg, "finish_reason": finish}
        if req.get("logprobs") and mode != "tool": choice["logprobs"] = {"content": logprob_tokens(out, schema)}
        self.send(200, {"id": "mock", "object": "chat.completion", "model": model, "choices": [choice],
                        "usage": {"prompt_tokens": len(system + text) // 4, "completion_tokens": len(out) // 4}})


if __name__ == "__main__":
    port = int(sys.argv[1]) if len(sys.argv) > 1 else 18300
    ThreadingHTTPServer(("127.0.0.1", port), H).serve_forever()
