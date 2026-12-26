#include <algorithm>
#include <bitset>
#include <cstdint>
#include <iostream>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

using Mask = std::uint32_t;
using Clause = std::vector<int>;
using Formula = std::vector<Clause>;

struct Revision {
	std::string name;
	std::string version;
};

struct Entry {
	std::string name;
	Formula clauses;
};

struct Book {
	std::vector<Revision> revisions;
	std::vector<Entry> entries;
};

struct EncodedClause {
	Mask positive = 0;
	Mask negative = 0;
};

int weight(Mask value) {
	return std::bitset<32>(value).count();
}

std::vector<EncodedClause> encode(const Book& book, const std::vector<int>& request, const std::vector<int>& active) {
	int n = book.revisions.size();
	Formula formula;
	for (int i = 0; i < n; ++i) {
		for (int j = i + 1; j < n; ++j) {
			if (book.revisions[i].name == book.revisions[j].name) {
				formula.push_back({-i - 1, -j - 1});
			}
		}
	}
	for (int literal : request) {
		formula.push_back({literal});
	}
	for (int i : active) {
		const auto& clauses = book.entries[i].clauses;
		formula.insert(formula.end(), clauses.begin(), clauses.end());
	}
	std::vector<EncodedClause> result;
	for (const Clause& clause : formula) {
		EncodedClause encoded;
		for (int literal : clause) {
			if (literal == 0 || literal > n || literal < -n) {
				throw std::runtime_error("Invalid literal");
			}
			if (literal > 0) {
				encoded.positive |= Mask(1) << (literal - 1);
			} else {
				encoded.negative |= Mask(1) << (-literal - 1);
			}
		}
		result.push_back(encoded);
	}
	return result;
}

bool satisfies(Mask assignment, const std::vector<EncodedClause>& formula) {
	for (const auto& clause : formula) {
		if (!(assignment & clause.positive) && !(~assignment & clause.negative)) {
			return false;
		}
	}
	return true;
}

std::vector<Mask> solve(const Book& book, const std::vector<int>& request, const std::vector<int>& active, bool firstOnly = false) {
	int n = book.revisions.size();
	if (n < 1 || n > 20) {
		throw std::runtime_error("Expected 1..20 revisions");
	}
	auto formula = encode(book, request, active);
	std::vector<Mask> result;
	int best = n + 1;
	for (Mask assignment = 0; assignment < (Mask(1) << n); ++assignment) {
		int count = weight(assignment);
		if (count > best || !satisfies(assignment, formula)) {
			continue;
		}
		if (firstOnly) {
			return {assignment};
		}
		if (count < best) {
			result.clear();
			best = count;
		}
		result.push_back(assignment);
	}
	return result;
}

std::vector<int> allEntries(const Book& book) {
	std::vector<int> result;
	for (int i = 0; i < static_cast<int>(book.entries.size()); ++i) {
		result.push_back(i);
	}
	return result;
}

std::vector<int> minimalConflict(const Book& book, const std::vector<int>& request) {
	auto active = allEntries(book);
	if (!solve(book, request, active, true).empty()) {
		return {};
	}
	for (std::size_t i = 0; i < active.size();) {
		auto candidate = active;
		candidate.erase(candidate.begin() + i);
		if (solve(book, request, candidate, true).empty()) {
			active = std::move(candidate);
		} else {
			++i;
		}
	}
	return active;
}

void printAssembly(const Book& book, Mask assignment) {
	bool first = true;
	for (std::size_t i = 0; i < book.revisions.size(); ++i) {
		if (assignment & (Mask(1) << i)) {
			if (!first) {
				std::cout << ", ";
			}
			std::cout << book.revisions[i].name << ' ' << book.revisions[i].version;
			first = false;
		}
	}
	if (first) {
		std::cout << "empty";
	}
	std::cout << '\n';
}

void resolve(const Book& book, const std::vector<int>& request) {
	auto assemblies = solve(book, request, allEntries(book));
	if (!assemblies.empty()) {
		std::cout << "SAT, minimum=" << weight(assemblies.front()) << '\n';
		for (Mask assembly : assemblies) {
			printAssembly(book, assembly);
		}
		return;
	}
	std::cout << "UNSAT\nMinimal conflict:\n";
	auto conflict = minimalConflict(book, request);
	if (conflict.empty()) {
		std::cout << "Hard constraints\n";
	}
	for (int i : conflict) {
		std::cout << book.entries[i].name << '\n';
	}
	for (std::size_t i = 0; i < conflict.size(); ++i) {
		auto candidate = conflict;
		candidate.erase(candidate.begin() + i);
		if (solve(book, request, candidate, true).empty()) {
			throw std::logic_error("Conflict is not minimal");
		}
	}
}

Book example() {
	return {
		{{"smelter", "1.0"}, {"belt", "1.0"}, {"belt", "2.0"},
		 {"inserter", "1.0"}, {"inserter", "2.0"}, {"power", "1.0"},
		 {"power", "2.0"}, {"station", "1.0"}},
		{{"R1", {{-1, 2, 3}, {-1, 4, 5}}},
		 {"R2", {{-2, 4}, {-2, 7}}},
		 {"R3", {{-3, 5}, {-3, 6}}},
		 {"R4", {{-5, -7}}},
		 {"R5", {{-8, 3}, {-8, 7}}}}
	};
}

int readCount(int min, int max) {
	int value;
	if (!(std::cin >> value) || value < min || value > max) {
		throw std::runtime_error("Invalid count");
	}
	return value;
}

int readLiteral(int n) {
	int literal;
	if (!(std::cin >> literal) || literal == 0 || literal < -n || literal > n) {
		throw std::runtime_error("Invalid literal");
	}
	return literal;
}

Book readBook() {
	Book book;
	int n = readCount(1, 20);
	for (int i = 0; i < n; ++i) {
		Revision revision;
		if (!(std::cin >> revision.name >> revision.version)) {
			throw std::runtime_error("Invalid revision");
		}
		for (const auto& previous : book.revisions) {
			if (previous.name == revision.name && previous.version == revision.version) {
				throw std::runtime_error("Duplicate revision");
			}
		}
		book.revisions.push_back(revision);
	}
	int m = readCount(0, 100);
	for (int i = 0; i < m; ++i) {
		Entry entry;
		if (!(std::cin >> entry.name)) {
			throw std::runtime_error("Invalid entry");
		}
		int clauses = readCount(1, 1000);
		for (int j = 0; j < clauses; ++j) {
			Clause clause;
			int length = readCount(0, 2 * n);
			for (int k = 0; k < length; ++k) {
				clause.push_back(readLiteral(n));
			}
			entry.clauses.push_back(clause);
		}
		book.entries.push_back(entry);
	}
	return book;
}

int main(int argc, char** argv) {
	try {
		if (argc == 2 && std::string(argv[1]) == "--input") {
			Book book = readBook();
			int count = readCount(0, 2 * book.revisions.size());
			std::vector<int> request;
			for (int i = 0; i < count; ++i) {
				request.push_back(readLiteral(book.revisions.size()));
			}
			resolve(book, request);
			return 0;
		}
		if (argc != 1) {
			throw std::runtime_error("Usage: b [--input]");
		}
		Book book = example();
		std::cout << "smelter\n";
		resolve(book, {1});
		std::cout << "\nsmelter + station\n";
		resolve(book, {1, 8});
		std::cout << "\nsmelter without inserter 1.0\n";
		resolve(book, {1, -4});
	} catch (const std::exception& e) {
		std::cerr << "Error: " << e.what() << '\n';
		return 1;
	}
}