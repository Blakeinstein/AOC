from std.os import getenv, makedirs
from std.os.path import exists
from std.pathlib import Path
from std.python import Python, PythonObject

comptime HOST = "adventofcode.com"
comptime VERSION = "0.1.0"


def load_token() raises -> Tuple[String, String]:
    var path = getenv("HOME") + "/.config/aocgo/session.token"
    if exists(path):
        var tok = String(Path(path).read_text().strip())
        if tok:
            return (tok, path)
    var env = String(getenv("AOC_SESSION_TOKEN").strip())
    if env:
        return (env, String("$AOC_SESSION_TOKEN"))
    raise Error(
        "no session token: put it in ~/.config/aocgo/session.token or"
        " $AOC_SESSION_TOKEN"
    )


def user_agent() -> String:
    var ua = getenv("AOC_USER_AGENT")
    return ua if ua else String("aocli-mojo/", VERSION)


@fieldwise_init
struct Response(Movable):
    var status: Int
    var body: String


def request(method: String, path: String, token: String, form: String = "") raises -> Response:
    var http = Python.import_module("http.client")
    var conn = http.HTTPSConnection(HOST, timeout=30)
    var headers = Python.dict()
    headers["User-Agent"] = user_agent()
    headers["Cookie"] = "session=" + token
    if method == "POST":
        headers["Content-Type"] = "application/x-www-form-urlencoded"
        conn.request(method, path, body=form, headers=headers)
    else:
        conn.request(method, path, headers=headers)
    var resp = conn.getresponse()
    var status = Int(py=resp.status)
    var body = String(py=resp.read().decode("utf-8", "replace"))
    conn.close()
    return Response(status, body^)


def urlencode(level: Int, answer: String) raises -> String:
    var parse = Python.import_module("urllib.parse")
    var d = Python.dict()
    d["level"] = String(level)
    d["answer"] = answer
    return String(py=parse.urlencode(d))


def now() raises -> Float64:
    return Float64(py=Python.import_module("time").time())


def est_date() raises -> Tuple[Int, Int, Int]:
    var time = Python.import_module("time")
    var t = time.gmtime(time.time() - 5 * 3600)
    return (Int(py=t.tm_year), Int(py=t.tm_mon), Int(py=t.tm_mday))


struct Cache:
    var root: String

    def __init__(out self, token: String) raises:
        var hashlib = Python.import_module("hashlib")
        var h = String(py=hashlib.sha256(PythonObject(token).encode()).hexdigest())
        var base = getenv("XDG_CACHE_HOME")
        if not base:
            base = getenv("HOME") + "/.cache"
        self.root = String(base, "/aocli-mojo/", h[byte=:16])

    def dir(self, year: Int, day: Int) raises -> String:
        var d = String(self.root, "/", year, "/", day)
        makedirs(d, exist_ok=True)
        return d^

    def read(self, year: Int, day: Int, name: String) raises -> Optional[String]:
        var p = self.dir(year, day) + "/" + name
        if exists(p):
            return Path(p).read_text()
        return None

    def write(self, year: Int, day: Int, name: String, data: String) raises:
        Path(self.dir(year, day) + "/" + name).write_text(data)

    def remove(self, year: Int, day: Int, name: String) raises:
        var p = self.dir(year, day) + "/" + name
        if exists(p):
            Python.import_module("os").remove(p)

    def load_state(self, year: Int, day: Int) raises -> PythonObject:
        var json = Python.import_module("json")
        var raw = self.read(year, day, "state.json")
        if raw:
            return json.loads(raw.value())
        return json.loads('{"submissions": {"1": [], "2": []}, "lockout_until": 0}')

    def save_state(self, year: Int, day: Int, state: PythonObject) raises:
        var json = Python.import_module("json")
        self.write(year, day, "state.json", String(py=json.dumps(state, indent=2)))
