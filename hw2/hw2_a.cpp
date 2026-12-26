#include <algorithm>
#include <cstdint>
#include <iomanip>
#include <iostream>
#include <numeric>
#include <random>
#include <string>
#include <unordered_set>
#include <utility>
#include <vector>

struct Graph {
	std::vector<std::vector<int>> edges;
	std::vector<int> degree;
	std::vector<std::pair<int, int>> arcs;
	int internal = 0;
};

struct Components {
	std::vector<int> id;
	std::vector<int> sizes;
	int largest = -1;
};

struct Statistics {
	int components = 0;
	int largest = 0;
	int distance = 0;
	int from = -1;
	int to = -1;
	std::uint64_t total = 0;
	std::uint64_t close = 0;
};

std::uint64_t randomBelow(std::mt19937_64& rng, std::uint64_t bound) {
	std::uint64_t limit = -bound % bound;
	std::uint64_t value;
	do {
		value = rng();
	} while (value < limit);
	return value % bound;
}

Graph generate(int n, int m, int groups, int locality, int preference, std::uint64_t seed) {
	std::mt19937_64 rng(seed);
	Graph graph{std::vector<std::vector<int>>(n), std::vector<int>(n), {}};
	int size = n / groups;
	std::vector<int> tickets(n);
	std::iota(tickets.begin(), tickets.end(), 0);
	std::vector<std::vector<int>> localTickets(groups);
	for (int i = 0; i < n; ++i) {
		localTickets[i / size].push_back(i);
	}
	std::unordered_set<std::uint64_t> used;
	used.reserve(m * 2);
	while (static_cast<int>(used.size()) < m) {
		int u = randomBelow(rng, n);
		int group = u / size;
		bool local = static_cast<int>(randomBelow(rng, 100)) < locality;
		bool weighted = static_cast<int>(randomBelow(rng, 100)) < preference;
		int v;
		if (weighted) {
			const auto& pool = local ? localTickets[group] : tickets;
			v = pool[randomBelow(rng, pool.size())];
		} else {
			v = local ? group * size + randomBelow(rng, size) : randomBelow(rng, n);
		}
		if (u == v || !used.insert(static_cast<std::uint64_t>(u) * n + v).second) {
			continue;
		}
		graph.arcs.emplace_back(u, v);
		graph.edges[u].push_back(v);
		graph.edges[v].push_back(u);
		++graph.degree[u];
		++graph.degree[v];
		graph.internal += u / size == v / size;
		tickets.push_back(u);
		tickets.push_back(v);
		localTickets[u / size].push_back(u);
		localTickets[v / size].push_back(v);
	}
	return graph;
}

std::vector<int> distances(const Graph& graph, const std::vector<bool>& removed, int start) {
	std::vector<int> dist(graph.edges.size(), -1);
	std::vector<int> queue;
	queue.reserve(graph.edges.size());
	dist[start] = 0;
	queue.push_back(start);
	for (std::size_t i = 0; i < queue.size(); ++i) {
		int u = queue[i];
		for (int v : graph.edges[u]) {
			if (!removed[v] && dist[v] == -1) {
				dist[v] = dist[u] + 1;
				queue.push_back(v);
			}
		}
	}
	return dist;
}

Components findComponents(const Graph& graph, const std::vector<bool>& removed) {
	int n = graph.edges.size();
	Components result{std::vector<int>(n, -1), {}, -1};
	std::vector<int> queue;
	queue.reserve(n);
	for (int start = 0; start < n; ++start) {
		if (removed[start] || result.id[start] != -1) {
			continue;
		}
		int id = result.sizes.size();
		queue.clear();
		queue.push_back(start);
		result.id[start] = id;
		for (std::size_t i = 0; i < queue.size(); ++i) {
			for (int v : graph.edges[queue[i]]) {
				if (!removed[v] && result.id[v] == -1) {
					result.id[v] = id;
					queue.push_back(v);
				}
			}
		}
		result.sizes.push_back(queue.size());
		if (result.largest == -1 || result.sizes[id] > result.sizes[result.largest]) {
			result.largest = id;
		}
	}
	return result;
}

std::vector<bool> removeHubs(const Graph& graph, int count) {
	std::vector<int> order(graph.degree.size());
	std::iota(order.begin(), order.end(), 0);
	std::sort(order.begin(), order.end(), [&](int a, int b) {
		if (graph.degree[a] != graph.degree[b]) {
			return graph.degree[a] > graph.degree[b];
		}
		return a < b;
	});
	std::vector<bool> removed(order.size());
	for (int i = 0; i < count; ++i) {
		removed[order[i]] = true;
	}
	return removed;
}

Statistics analyze(const Graph& graph, const std::vector<bool>& removed, int samples, std::uint64_t seed) {
	std::mt19937_64 rng(seed);
	Components comp = findComponents(graph, removed);
	std::vector<int> alive, largest;
	for (int i = 0; i < static_cast<int>(removed.size()); ++i) {
		if (!removed[i]) {
			alive.push_back(i);
			if (comp.id[i] == comp.largest) {
				largest.push_back(i);
			}
		}
	}
	Statistics result;
	result.components = comp.sizes.size();
	result.largest = largest.size();
	for (int i = 0; i < samples + 64; ++i) {
		const auto& pool = i < samples ? alive : largest;
		int start = pool[randomBelow(rng, pool.size())];
		auto dist = distances(graph, removed, start);
		for (int v : alive) {
			if (v != start && i < samples) {
				++result.total;
				if (dist[v] >= 0 && dist[v] <= 6) {
					++result.close;
				}
			}
			if (comp.id[start] == comp.largest && dist[v] > result.distance) {
				result.distance = dist[v];
				result.from = start;
				result.to = v;
			}
		}
	}
	return result;
}

void print(const char* name, const Graph& graph, const Statistics& stats, int n, int removed) {
	std::cout << name << ',' << removed << ',' << graph.internal << ','
		<< *std::max_element(graph.degree.begin(), graph.degree.end()) << ','
		<< stats.components << ',' << stats.largest << ','
		<< std::fixed << std::setprecision(4) << 100.0 * stats.largest / (n - removed) << ','
		<< stats.distance << ',' << stats.from + 1 << ',' << stats.to + 1 << ','
		<< stats.close << ',' << stats.total << ',' << 100.0 * stats.close / stats.total << '\n';
}

int main(int argc, char** argv) {
	const int n = 10000;
	const int m = 50000;
	const int groups = 10;
	const int samples = 160;
	const int hubs = 50;
	const std::uint64_t seed = 2026;
	if (argc == 2 && std::string(argv[1]) == "--edges") {
		Graph graph = generate(n, m, groups, 95, 80, seed);
		std::cout << "from,to\n";
		for (auto [u, v] : graph.arcs) {
			std::cout << u + 1 << "," << v + 1 << '\n';
		}
		return 0;
	}
	if (argc != 1) {
		std::cerr << "Usage: a [--edges]\n";
		return 1;
	}
	std::cout << "model,removed,original_internal_arcs,original_max_degree,components,largest,largest_pct,diameter_lower_bound,from,to,close,total,close_pct\n";
	struct Experiment {
		const char* name;
		int locality;
		int preference;
	};
	const Experiment experiments[] = {
		{"main", 95, 80},
		{"random", 0, 0},
		{"locality", 99, 80},
		{"preference", 95, 0}
	};
	for (const auto& e : experiments) {
		Graph graph = generate(n, m, groups, e.locality, e.preference, seed);
		std::vector<bool> removed(n);
		print(e.name, graph, analyze(graph, removed, samples, seed + 1), n, 0);
		removed = removeHubs(graph, hubs);
		print(e.name, graph, analyze(graph, removed, samples, seed + 1), n, hubs);
	}
}