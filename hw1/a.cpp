#include <algorithm>
#include <array>
#include <chrono>
#include <cctype>
#include <cstdint>
#include <iomanip>
#include <iostream>
#include <memory>
#include <set>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

using Mask = std::uint64_t;
using Values = std::array<Mask, 26>;
using Clock = std::chrono::steady_clock;

Mask universe(int n) {
	return (Mask(1) << n) - 1;
}

Mask setUnion(Mask a, Mask b) {
	return a | b;
}

Mask intersect(Mask a, Mask b) {
	return a & b;
}

Mask difference(Mask a, Mask b) {
	return a & ~b;
}

Mask symmetricDifference(Mask a, Mask b) {
	return a ^ b;
}

bool subset(Mask a, Mask b) {
	return (a & ~b) == 0;
}

int cardinality(Mask a) {
	int n = 0;
	while (a) {
		a &= a - 1;
		++n;
	}
	return n;
}

std::vector<Mask> powerSet(Mask a) {
	if (cardinality(a) > 20) {
		throw std::runtime_error("Power set too large");
	}
	std::vector<Mask> result;
	for (Mask s = a; ; s = (s - 1) & a) {
		result.push_back(s);
		if (s == 0) {
			break;
		}
	}
	std::sort(result.begin(), result.end());
	return result;
}

std::string show(Mask a, int n) {
	std::string s = "{";
	bool first = true;
	for (int i = 0; i < n; ++i) {
		if ((a >> i) & 1) {
			if (!first) {
				s += ",";
			}
			s += std::to_string(i + 1);
			first = false;
		}
	}
	return s + "}";
}

struct Node {
	char op;
	std::unique_ptr<Node> left, right;

	Mask eval(const Values& v, Mask u) const {
		if (op >= 'A' && op <= 'Z') {
			return v[op - 'A'];
		}
		Mask a = left->eval(v, u);
		if (op == '~') {
			return u ^ a;
		}
		Mask b = right->eval(v, u);
		switch (op) {
			case '|':
				return setUnion(a, b);
			case '&':
				return intersect(a, b);
			case '-':
				return difference(a, b);
			case '^':
				return symmetricDifference(a, b);
		}
		throw std::logic_error("Unknown operation");
	}
};

std::string normalize(std::string s) {
	const std::pair<std::string, std::string> replacements[] = {
		{"∪", "|"},
		{"∩", "&"},
		{"∖", "-"},
		{"\\", "-"},
		{"△", "^"},
		{"Δ", "^"},
		{"¬", "~"}
	};

	for (const auto& p : replacements) {
		std::size_t pos = 0;
		while ((pos = s.find(p.first, pos)) != std::string::npos) {
			s.replace(pos, p.first.size(), p.second);
			pos += p.second.size();
		}
	}
	return s;
}

class Parser {
	std::string s;
	std::size_t pos = 0;
	std::set<char>& variables;

	using Ptr = std::unique_ptr<Node>;

	void spaces() {
		while (pos < s.size() && std::isspace(static_cast<unsigned char>(s[pos]))) {
			++pos;
		}
	}

	bool take(char c) {
		spaces();
		if (pos < s.size() && s[pos] == c) {
			++pos;
			return true;
		}
		return false;
	}

	std::runtime_error error(const std::string& msg) {
		return std::runtime_error(msg + " at position " + std::to_string(pos + 1));
	}

	Ptr make(char op, Ptr left = nullptr, Ptr right = nullptr) {
		return std::make_unique<Node>(Node{op, std::move(left), std::move(right)});
	}

	Ptr atom() {
		spaces();
		if (take('~')) {
			return make('~', atom());
		}
		if (take('(')) {
			auto a = expr();
			if (!take(')')) {
				throw error("Expected ')'");
			}
			return a;
		}
		spaces();
		if (pos < s.size() && s[pos] >= 'A' && s[pos] <= 'Z') {
			char c = s[pos++];
			variables.insert(c);
			return make(c);
		}
		throw error("Expected variable A-Z, '~' or '('");
	}

	Ptr term() {
		auto a = atom();
		while (true) {
			if (take('&')) {
				a = make('&', std::move(a), atom());
			} else if (take('-')) {
				a = make('-', std::move(a), atom());
			} else {
				return a;
			}
		}
	}

	Ptr xors() {
		auto a = term();
		while (take('^')) {
			a = make('^', std::move(a), term());
		}
		return a;
	}

	Ptr expr() {
		auto a = xors();
		while (take('|')) {
			a = make('|', std::move(a), xors());
		}
		return a;
	}

public:
	Parser(std::string text, std::set<char>& vars)
		: s(normalize(std::move(text))), variables(vars) {
	}

	Ptr parse() {
		auto result = expr();
		spaces();
		if (pos != s.size()) {
			throw error("Unexpected character");
		}
		return result;
	}
};

struct Equation {
	std::vector<char> vars;
	std::unique_ptr<Node> left, right;

	explicit Equation(const std::string& text) {
		auto p = text.find('=');
		if (p == std::string::npos || text.find('=', p + 1) != std::string::npos) {
			throw std::runtime_error("Expected exactly one '='");
		}
		std::set<char> v;
		left = Parser(text.substr(0, p), v).parse();
		right = Parser(text.substr(p + 1), v).parse();
		vars.assign(v.begin(), v.end());
	}
};

struct Result {
	bool law;
	Mask checked, witness, lhs, rhs;
};

template <class Evaluate>
Result enumerate(int k, int n, Evaluate evaluate) {
	if (n < 0 || n > 63 || k * n > 62) {
		throw std::runtime_error("Too many assignments");
	}
	Mask count = Mask(1) << (k * n);
	Mask u = universe(n);
	for (Mask code = 0; code < count; ++code) {
		auto values = evaluate(code, u, n);
		if (values.first != values.second) {
			return {false, code + 1, code, values.first, values.second};
		}
	}
	return {true, count, 0, 0, 0};
}

Values decode(Mask code, int n, const std::vector<char>& vars) {
	Values v{};
	for (char c : vars) {
		v[c - 'A'] = code & universe(n);
		code >>= n;
	}
	return v;
}

Result check(const Equation& e, int n, bool fast) {
	if (n < 0 || n > 63) {
		throw std::runtime_error("Universe size must be 0..63");
	}
	int width = fast && n > 0 ? 1 : n;
	return enumerate(static_cast<int>(e.vars.size()), width, [&](Mask code, Mask u, int w) {
		Values v = decode(code, w, e.vars);
		return std::make_pair(e.left->eval(v, u), e.right->eval(v, u));
	});
}

void printResult(const Equation& e, int n, bool fast, const Result& r) {
	std::cout << (fast ? "fast: " : "full: ") << (r.law ? "LAW" : "TYPO")
		<< ", checked=" << r.checked;
	if (!r.law) {
		auto v = decode(r.witness, fast && n > 0 ? 1 : n, e.vars);
		for (char c : e.vars) {
			std::cout << " " << c << "=" << show(v[c - 'A'], n);
		}
		std::cout << " LHS=" << show(e.left->eval(v, universe(n)), n)
			<< " RHS=" << show(e.right->eval(v, universe(n)), n);
	}
	std::cout << "\n";
}

Mask benchLeft(Mask a, Mask b, Mask c, Mask d) {
	return (a | b) & (c | d);
}

Mask benchRight(Mask a, Mask b, Mask c, Mask d) {
	return (a & c) | (a & d) | (b & c) | (b & d);
}

using BenchFunction = Mask (*)(Mask, Mask, Mask, Mask);

BenchFunction volatile leftFunction = benchLeft;
BenchFunction volatile rightFunction = benchRight;

Result benchCheck(int n) {
	return enumerate(4, n, [](Mask code, Mask u, int w) {
		Mask a = code & u;
		Mask b = (code >> w) & u;
		Mask c = (code >> (2 * w)) & u;
		Mask d = (code >> (3 * w)) & u;
		return std::make_pair(leftFunction(a, b, c, d), rightFunction(a, b, c, d));
	});
}

std::pair<double, Mask> measure(int n) {
	auto begin = Clock::now();
	Mask reps = 0;
	Mask checked = 0;
	double elapsed = 0;
	do {
		auto r = benchCheck(n);
		if (!r.law) {
			throw std::logic_error("Benchmark must be a law");
		}
		checked = r.checked;
		++reps;
		elapsed = std::chrono::duration<double>(Clock::now() - begin).count();
	} while (elapsed < 0.03);
	return {elapsed / reps, checked};
}

void benchmark(int upTo) {
	std::cout << "n,full_checks,fast_checks,full_seconds,fast_seconds,measured_ratio,theoretical_ratio\n";
	for (int n = 1; n <= upTo; ++n) {
		auto full = measure(n);
		auto fast = measure(1);
		std::cout << n << "," << full.second << "," << fast.second << ","
			<< std::setprecision(10) << full.first << "," << fast.first << ","
			<< full.first / fast.first << "," << full.second / fast.second << std::endl;
	}
}

void tests() {
	Mask a = 5, b = 6;
	if (setUnion(a, b) != 7 || intersect(a, b) != 4 || difference(a, b) != 1 ||
		symmetricDifference(a, b) != 3 || !subset(1, a) || subset(2, a) ||
		cardinality(a) != 2 || powerSet(a) != std::vector<Mask>{0, 1, 4, 5}) {
		throw std::logic_error("Set operations failed");
	}

	const std::pair<std::string, bool> cases[] = {
		{"~(A|B)=~A&~B", true},
		{"~(A&B)=~A|~B", true},
		{"A&(B|C)=(A&B)|(A&C)", true},
		{"~~A=A", true},
		{"A-B=A", false},
		{"A^B=B^A", true},
		{"(A-B)-C=A-(B-C)", false}
	};

	for (auto& c : cases) {
		Equation e(c.first);
		auto full = check(e, 3, false);
		auto fast = check(e, 3, true);
		if (full.law != c.second || fast.law != c.second) {
			throw std::logic_error("Test failed");
		}
		std::cout << c.first << " predicted=" << (c.second ? "LAW" : "TYPO") << "\n";
		printResult(e, 3, false, full);
		printResult(e, 3, true, fast);
	}

	for (const std::string invalid : {"A|B)=A", "(A|B=A", "A&&B=A", "A=B=C", "A= "}) {
		bool rejected = false;
		try {
			Equation e(invalid);
		} catch (const std::runtime_error& ex) {
			rejected = true;
			std::cout << "Invalid '" << invalid << "': " << ex.what() << "\n";
		}
		if (!rejected) {
			throw std::logic_error("Invalid expression accepted");
		}
	}

	Equation unicode("A∩(B∪C)=(A∩B)∪(A∩C)");
	if (!check(unicode, 3, true).law) {
		throw std::logic_error("Unicode test failed");
	}

	Equation empty("A-B=A");
	if (!check(empty, 0, false).law || !check(empty, 0, true).law) {
		throw std::logic_error("Empty universe test failed");
	}
	std::cout << "All tests passed.\n";
}

int main(int argc, char** argv) {
	try {
		if (argc == 1 || std::string(argv[1]) == "--test") {
			tests();
			return 0;
		}
		if (std::string(argv[1]) == "--bench") {
			int n = argc >= 3 ? std::stoi(argv[2]) : 8;
			if (n < 1 || n > 8) {
				throw std::runtime_error("Benchmark n must be 1..8");
			}
			benchmark(n);
			return 0;
		}
		if (argc != 4) {
			throw std::runtime_error("Usage: identity full|fast N 'expression=expression'");
		}
		std::string mode(argv[1]);
		if (mode != "full" && mode != "fast") {
			throw std::runtime_error("Unknown mode");
		}
		int n = std::stoi(argv[2]);
		Equation e(argv[3]);
		printResult(e, n, mode == "fast", check(e, n, mode == "fast"));
	} catch (const std::exception& e) {
		std::cerr << "Error: " << e.what() << "\n";
		return 1;
	}
}
