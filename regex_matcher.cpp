#include <bits/stdc++.h>
using namespace std;

struct ParseError : runtime_error { using runtime_error::runtime_error; };

struct CharTerm {
    enum Type { RANGE, DIGIT, NOT_DIGIT, WORD, NOT_WORD, SPACE, NOT_SPACE } type;
    unsigned char lo = 0, hi = 0;
};

struct Node {
    enum Type { EMPTY, LITERAL, DOT, CLASS, CONCAT, ALT, REPEAT, ANCHOR_START, ANCHOR_END, WORD_BOUNDARY, NOT_WORD_BOUNDARY } type;
    int id = -1;
    char literal = 0;
    bool negated = false;
    vector<CharTerm> terms;
    vector<shared_ptr<Node>> children;
    shared_ptr<Node> child;
    int min_rep = 0;
    int max_rep = -1; // -1 means infinity
    bool greedy = true;
    explicit Node(Type t) : type(t) {}
};

static bool is_space(unsigned char c) { return c==' ' || c=='\t' || c=='\n' || c=='\r' || c=='\f' || c=='\v'; }
static bool is_digit(unsigned char c) { return c >= '0' && c <= '9'; }
static bool is_word(unsigned char c) { return isalnum(c) || c == '_'; }

static bool term_matches(const CharTerm& t, unsigned char c) {
    switch (t.type) {
        case CharTerm::RANGE: return t.lo <= c && c <= t.hi;
        case CharTerm::DIGIT: return is_digit(c);
        case CharTerm::NOT_DIGIT: return !is_digit(c);
        case CharTerm::WORD: return is_word(c);
        case CharTerm::NOT_WORD: return !is_word(c);
        case CharTerm::SPACE: return is_space(c);
        case CharTerm::NOT_SPACE: return !is_space(c);
    }
    return false;
}

static shared_ptr<Node> make_node(Node::Type t) { return make_shared<Node>(t); }

class Parser {
    string s;
    size_t p = 0;
    int next_id = 0;

    bool eof() const { return p >= s.size(); }
    char peek() const { return eof() ? '\0' : s[p]; }
    char get() { return eof() ? '\0' : s[p++]; }

    static bool is_meta(char c) {
        return c == '.' || c == '^' || c == '$' || c == '*' || c == '+' || c == '?' ||
               c == '{' || c == '}' || c == '[' || c == ']' || c == '(' || c == ')' ||
               c == '|' || c == '\\';
    }

    void assign_ids(const shared_ptr<Node>& n) {
        if (!n || n->id != -1) return;
        n->id = next_id++;
        if (n->child) assign_ids(n->child);
        for (auto& c : n->children) assign_ids(c);
    }

    shared_ptr<Node> parse_expr() {
        vector<shared_ptr<Node>> parts;
        parts.push_back(parse_concat());
        while (!eof() && peek() == '|') {
            get();
            parts.push_back(parse_concat());
        }
        if (parts.size() == 1) return parts[0];
        auto n = make_node(Node::ALT);
        n->children = move(parts);
        return n;
    }

    shared_ptr<Node> parse_concat() {
        vector<shared_ptr<Node>> parts;
        while (!eof() && peek() != ')' && peek() != '|') parts.push_back(parse_repeat());
        if (parts.empty()) return make_node(Node::EMPTY);
        if (parts.size() == 1) return parts[0];
        auto n = make_node(Node::CONCAT);
        n->children = move(parts);
        return n;
    }

    shared_ptr<Node> parse_repeat() {
        auto atom = parse_atom();
        while (!eof()) {
            int mn = -1, mx = -1;
            bool quant = true;
            char c = peek();
            if (c == '*') { get(); mn = 0; mx = -1; }
            else if (c == '+') { get(); mn = 1; mx = -1; }
            else if (c == '?') { get(); mn = 0; mx = 1; }
            else if (c == '{') {
                size_t save = p;
                if (!parse_braces(mn, mx)) { p = save; quant = false; }
            } else quant = false;
            if (!quant) break;
            if (atom->type == Node::ANCHOR_START || atom->type == Node::ANCHOR_END || atom->type == Node::WORD_BOUNDARY || atom->type == Node::NOT_WORD_BOUNDARY)
                throw ParseError("nothing to repeat");
            bool greedy = true;
            if (!eof() && peek() == '?') { get(); greedy = false; }
            else if (!eof() && peek() == '+') { get(); greedy = true; } // Python 3.11 possessive quantifier: same count for standalone search here
            if (!eof() && (peek() == '*' || peek() == '+' || peek() == '?'))
                throw ParseError("multiple repeat");
            auto r = make_node(Node::REPEAT);
            r->child = atom;
            r->min_rep = mn;
            r->max_rep = mx;
            r->greedy = greedy;
            atom = r;
        }
        return atom;
    }

    bool parse_braces(int& mn, int& mx) {
        size_t save = p;
        if (get() != '{') return false;
        string a, b;
        bool comma = false;
        while (!eof() && isdigit((unsigned char)peek())) a.push_back(get());
        if (!eof() && peek() == ',') {
            comma = true; get();
            while (!eof() && isdigit((unsigned char)peek())) b.push_back(get());
        }
        if (eof() || peek() != '}') { p = save; return false; }
        if (a.empty() && (!comma || b.empty())) { p = save; return false; }
        get();
        long long x = a.empty() ? 0 : stoll(a);
        long long y = 0;
        if (!comma) y = x;
        else y = b.empty() ? -1 : stoll(b);
        if (y != -1 && x > y) throw ParseError("min repeat greater than max repeat");
        if (x > 1000000 || y > 1000000) throw ParseError("repeat count too large");
        mn = (int)x;
        mx = (int)y;
        return true;
    }

    CharTerm escape_term(bool in_class) {
        if (eof()) throw ParseError("bad escape");
        char c = get();
        switch (c) {
            case 'd': return {CharTerm::DIGIT,0,0};
            case 'D': return {CharTerm::NOT_DIGIT,0,0};
            case 'w': return {CharTerm::WORD,0,0};
            case 'W': return {CharTerm::NOT_WORD,0,0};
            case 's': return {CharTerm::SPACE,0,0};
            case 'S': return {CharTerm::NOT_SPACE,0,0};
            case 'n': return {CharTerm::RANGE,'\n','\n'};
            case 't': return {CharTerm::RANGE,'\t','\t'};
            case 'r': return {CharTerm::RANGE,'\r','\r'};
            case 'f': return {CharTerm::RANGE,'\f','\f'};
            case 'v': return {CharTerm::RANGE,'\v','\v'};
            default:
                if (isalpha((unsigned char)c)) throw ParseError("bad escape");
                return {CharTerm::RANGE,(unsigned char)c,(unsigned char)c};
        }
    }

    shared_ptr<Node> parse_escape_atom() {
        if (eof()) throw ParseError("bad escape");
        char c = get();
        if (c == 'b') return make_node(Node::WORD_BOUNDARY);
        if (c == 'B') return make_node(Node::NOT_WORD_BOUNDARY);
        if (c == 'A') return make_node(Node::ANCHOR_START);
        if (c == 'Z') return make_node(Node::ANCHOR_END);

        CharTerm t;
        switch (c) {
            case 'd': t = {CharTerm::DIGIT,0,0}; break;
            case 'D': t = {CharTerm::NOT_DIGIT,0,0}; break;
            case 'w': t = {CharTerm::WORD,0,0}; break;
            case 'W': t = {CharTerm::NOT_WORD,0,0}; break;
            case 's': t = {CharTerm::SPACE,0,0}; break;
            case 'S': t = {CharTerm::NOT_SPACE,0,0}; break;
            case 'n': t = {CharTerm::RANGE,'\n','\n'}; break;
            case 't': t = {CharTerm::RANGE,'\t','\t'}; break;
            case 'r': t = {CharTerm::RANGE,'\r','\r'}; break;
            case 'f': t = {CharTerm::RANGE,'\f','\f'}; break;
            case 'v': t = {CharTerm::RANGE,'\v','\v'}; break;
            default:
                if (isalpha((unsigned char)c)) throw ParseError("bad escape");
                t = {CharTerm::RANGE,(unsigned char)c,(unsigned char)c};
        }

        if (t.type == CharTerm::RANGE && t.lo == t.hi) {
            auto n = make_node(Node::LITERAL);
            n->literal = (char)t.lo;
            return n;
        }
        auto n = make_node(Node::CLASS);
        n->terms.push_back(t);
        return n;
    }

    shared_ptr<Node> parse_class() {
        get(); // [
        auto n = make_node(Node::CLASS);
        if (!eof() && peek() == '^') { n->negated = true; get(); }
        bool first = true;
        bool closed = false;
        while (!eof()) {
            if (peek() == ']' && !first) { get(); closed = true; break; }
            CharTerm left;
            if (peek() == '\\') { get(); left = escape_term(true); }
            else { unsigned char c = (unsigned char)get(); left = {CharTerm::RANGE,c,c}; }

            if (!eof() && peek() == '-' && p + 1 < s.size() && s[p+1] != ']' && left.type == CharTerm::RANGE) {
                get();
                CharTerm right;
                if (peek() == '\\') { get(); right = escape_term(true); }
                else { unsigned char c = (unsigned char)get(); right = {CharTerm::RANGE,c,c}; }
                if (right.type == CharTerm::RANGE) {
                    if (left.lo > right.lo) throw ParseError("bad character range");
                    left.hi = right.lo;
                    n->terms.push_back(left);
                } else {
                    n->terms.push_back(left);
                    n->terms.push_back({CharTerm::RANGE,'-','-'});
                    n->terms.push_back(right);
                }
            } else {
                n->terms.push_back(left);
            }
            first = false;
        }
        if (!closed) throw ParseError("unterminated character set");
        if (n->terms.empty()) throw ParseError("empty character set");
        return n;
    }

    shared_ptr<Node> parse_atom() {
        if (eof()) return make_node(Node::EMPTY);
        char c = peek();
        if (c == '*' || c == '+' || c == '?' || c == '}') throw ParseError("nothing to repeat");
        if (c == '.') { get(); return make_node(Node::DOT); }
        if (c == '^') { get(); return make_node(Node::ANCHOR_START); }
        if (c == '$') { get(); return make_node(Node::ANCHOR_END); }
        if (c == '[') return parse_class();
        if (c == '(') {
            get();
            if (!eof() && peek() == '?') {
                get();
                if (!eof() && peek() == ':') get();
                else throw ParseError("unsupported group extension");
            }
            auto n = parse_expr();
            if (eof() || get() != ')') throw ParseError("unbalanced parenthesis");
            return n;
        }
        if (c == ')') throw ParseError("unbalanced parenthesis");
        if (c == '\\') { get(); return parse_escape_atom(); }
        get();
        auto n = make_node(Node::LITERAL);
        n->literal = c;
        return n;
    }

public:
    explicit Parser(string pattern) : s(move(pattern)) {}
    shared_ptr<Node> parse(int& node_count) {
        auto root = parse_expr();
        if (!eof()) throw ParseError("unexpected token");
        assign_ids(root);
        node_count = next_id;
        return root;
    }
};

class Matcher {
    const string& text;
    vector<unordered_map<int, vector<int>>> memo;
    vector<unordered_set<int>> active;

    vector<int> unique_keep_order(vector<int> v) {
        vector<int> out;
        unordered_set<int> seen;
        for (int x : v) if (seen.insert(x).second) out.push_back(x);
        return out;
    }

    vector<int> match_repeat(const shared_ptr<Node>& n, int pos) {
        vector<int> ans;
        int text_len = (int)text.size();
        int natural_limit = n->max_rep == -1 ? n->min_rep + text_len - pos + 2 : n->max_rep;
        natural_limit = min(natural_limit, 1000000);

        function<void(int,int)> dfs = [&](int cur, int cnt) {
            auto accept_current = [&]() {
                if (cnt >= n->min_rep) ans.push_back(cur);
            };
            if (!n->greedy) accept_current();
            if (cnt < natural_limit) {
                vector<int> nxt = match(n->child, cur);
                for (int np : nxt) {
                    if (np == cur) continue; // prevents infinite loops on zero-width repetitions
                    dfs(np, cnt + 1);
                }
                if (n->min_rep > cnt) {
                    // zero-length child can still satisfy the minimum count once; the end position is unchanged
                    vector<int> z = match(n->child, cur);
                    bool has_zero = find(z.begin(), z.end(), cur) != z.end();
                    if (has_zero) dfs(cur, n->min_rep);
                }
            }
            if (n->greedy) accept_current();
        };
        dfs(pos, 0);
        return unique_keep_order(ans);
    }

public:
    Matcher(const string& t, int nodes) : text(t), memo(nodes), active(nodes) {}

    vector<int> match(const shared_ptr<Node>& n, int pos) {
        if (pos < 0 || pos > (int)text.size()) return {};
        auto it = memo[n->id].find(pos);
        if (it != memo[n->id].end()) return it->second;
        if (active[n->id].count(pos)) return {};
        active[n->id].insert(pos);

        vector<int> res;
        switch (n->type) {
            case Node::EMPTY:
                res.push_back(pos); break;
            case Node::LITERAL:
                if (pos < (int)text.size() && text[pos] == n->literal) res.push_back(pos + 1);
                break;
            case Node::DOT:
                if (pos < (int)text.size() && text[pos] != '\n') res.push_back(pos + 1);
                break;
            case Node::CLASS: {
                if (pos < (int)text.size()) {
                    unsigned char c = (unsigned char)text[pos];
                    bool ok = false;
                    for (const auto& t : n->terms) if (term_matches(t, c)) { ok = true; break; }
                    if (n->negated) ok = !ok;
                    if (ok) res.push_back(pos + 1);
                }
                break;
            }
            case Node::ANCHOR_START:
                if (pos == 0) res.push_back(pos);
                break;
            case Node::ANCHOR_END:
                if (pos == (int)text.size()) res.push_back(pos);
                break;
            case Node::WORD_BOUNDARY: {
                bool left = pos > 0 && is_word((unsigned char)text[pos - 1]);
                bool right = pos < (int)text.size() && is_word((unsigned char)text[pos]);
                if (left != right) res.push_back(pos);
                break;
            }
            case Node::NOT_WORD_BOUNDARY: {
                bool left = pos > 0 && is_word((unsigned char)text[pos - 1]);
                bool right = pos < (int)text.size() && is_word((unsigned char)text[pos]);
                if (left == right) res.push_back(pos);
                break;
            }
            case Node::ALT:
                for (const auto& ch : n->children) {
                    vector<int> v = match(ch, pos);
                    res.insert(res.end(), v.begin(), v.end());
                }
                res = unique_keep_order(res);
                break;
            case Node::CONCAT: {
                vector<int> cur = {pos};
                for (const auto& ch : n->children) {
                    vector<int> nxt;
                    for (int cp : cur) {
                        vector<int> v = match(ch, cp);
                        nxt.insert(nxt.end(), v.begin(), v.end());
                    }
                    cur = unique_keep_order(nxt);
                    if (cur.empty()) break;
                }
                res = move(cur);
                break;
            }
            case Node::REPEAT:
                res = match_repeat(n, pos);
                break;
        }
        active[n->id].erase(pos);
        memo[n->id][pos] = res;
        return res;
    }
};

struct CompiledRegex {
    bool ok = false;
    shared_ptr<Node> root;
    int nodes = 0;
};

static string trim_ascii(const string& x) {
    size_t l = 0, r = x.size();
    while (l < r && is_space((unsigned char)x[l])) ++l;
    while (r > l && is_space((unsigned char)x[r-1])) --r;
    return x.substr(l, r-l);
}

static int count_findall(const CompiledRegex& re, const string& line) {
    if (!re.ok) return -1;
    int n = (int)line.size();
    int count = 0;
    int start = 0;
    bool previous_was_empty = false;

    while (start <= n) {
        bool found = false;
        int match_start = -1;
        int match_end = -1;

        for (int s = start; s <= n; ++s) {
            Matcher m(line, re.nodes);
            vector<int> ends = m.match(re.root, s);

            if (previous_was_empty && s == start) {
                vector<int> filtered;
                for (int e : ends) if (e > s) filtered.push_back(e);
                ends.swap(filtered);
            }

            if (!ends.empty()) {
                match_start = s;
                match_end = ends[0];
                found = true;
                break;
            }
        }

        if (!found) {
            if (previous_was_empty) {
                ++start;
                previous_was_empty = false;
                continue;
            }
            break;
        }

        ++count;
        if (match_end == match_start) {
            start = match_start;
            previous_was_empty = true;
        } else {
            start = match_end;
            previous_was_empty = false;
        }
    }
    return count;
}

int main(int argc, char** argv) {
    if (argc != 4) return 2;
    ifstream re_in(argv[1]);
    ifstream text_in(argv[2]);
    ofstream out(argv[3]);
    if (!re_in || !text_in || !out) return 2;

    vector<CompiledRegex> regexes;
    string line;
    while (getline(re_in, line)) {
        string pat = trim_ascii(line);
        if (pat.empty()) continue;
        CompiledRegex cr;
        try {
            Parser parser(pat);
            cr.root = parser.parse(cr.nodes);
            cr.ok = true;
        } catch (...) {
            cr.ok = false;
        }
        regexes.push_back(cr);
    }

    while (getline(text_in, line)) {
        string txt = trim_ascii(line);
        if (txt.empty()) continue;
        for (size_t i = 0; i < regexes.size(); ++i) {
            if (i) out << ' ';
            out << count_findall(regexes[i], txt);
        }
        out << '\n';
    }
    return 0;
}
