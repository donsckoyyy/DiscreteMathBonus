#include <algorithm>
#include <array>
#include <bitset>
#include <cstdint>
#include <iomanip>
#include <iostream>
#include <stdexcept>

using Table = std::array<int, 16>;
using Matrix = std::array<Table, 16>;

const Table s = {12, 5, 6, 11, 9, 0, 10, 13, 3, 14, 15, 8, 4, 7, 1, 2};

int weight(int x) {
	return std::bitset<16>(x).count();
}

Table inverse(const Table& box) {
	Table result;
	result.fill(-1);
	for (int x = 0; x < 16; ++x) {
		int y = box[x];
		if (y < 0 || y >= 16 || result[y] != -1) {
			throw std::runtime_error("Not a permutation");
		}
		result[y] = x;
	}
	return result;
}

Table coordinate(const Table& box, int bit) {
	Table values{};
	for (int x = 0; x < 16; ++x) {
		values[x] = (box[x] >> bit) & 1;
	}
	return values;
}

Table anf(Table values) {
	for (int i = 0; i < 4; ++i) {
		for (int x = 0; x < 16; ++x) {
			if (x & (1 << i)) {
				values[x] ^= values[x ^ (1 << i)];
			}
		}
	}
	return values;
}

int evaluate(const Table& coefficients, int x) {
	int result = 0;
	for (int m = 0; m < 16; ++m) {
		if ((m & x) == m) {
			result ^= coefficients[m];
		}
	}
	return result;
}

void printMonomial(int mask) {
	if (mask == 0) {
		std::cout << '1';
	}
	for (int i = 0; i < 4; ++i) {
		if (mask & (1 << i)) {
			std::cout << 'x' << i;
		}
	}
}

struct Affine {
	int mask;
	int constant;
	int distance;
};

Affine nearestAffine(const Table& values) {
	Affine best{0, 0, 17};
	for (int m = 0; m < 16; ++m) {
		for (int c = 0; c < 2; ++c) {
			int distance = 0;
			for (int x = 0; x < 16; ++x) {
				distance += values[x] != ((weight(x & m) & 1) ^ c);
			}
			if (distance < best.distance) {
				best = {m, c, distance};
			}
		}
	}
	return best;
}

Matrix ddt(const Table& box) {
	Matrix result{};
	for (int a = 0; a < 16; ++a) {
		for (int x = 0; x < 16; ++x) {
			++result[a][box[x] ^ box[x ^ a]];
		}
	}
	return result;
}

void printDdt(const Table& box) {
	Matrix matrix = ddt(box);
	std::cout << "DDT\n   ";
	for (int b = 0; b < 16; ++b) {
		std::cout << std::hex << std::setw(3) << b;
	}
	std::cout << '\n';
	int bestA = 1, bestB = 0;
	for (int a = 0; a < 16; ++a) {
		std::cout << std::hex << std::setw(2) << a << ' ' << std::dec;
		int sum = 0;
		for (int b = 0; b < 16; ++b) {
			std::cout << std::setw(3) << matrix[a][b];
			sum += matrix[a][b];
			if (a != 0 && matrix[a][b] > matrix[bestA][bestB]) {
				bestA = a;
				bestB = b;
			}
		}
		if (sum != 16) {
			throw std::logic_error("Invalid DDT row");
		}
		std::cout << '\n';
	}
	std::cout << "max=" << matrix[bestA][bestB] << " a=" << std::hex << bestA << " b=" << bestB << '\n';
	int count = 0;
	for (int x = 0; x < 16; ++x) {
		if ((box[x] ^ box[x ^ bestA]) == bestB) {
			std::cout << '(' << x << ',' << (x ^ bestA) << ") ";
			++count;
		}
	}
	std::cout << std::dec << " count=" << count << '\n';
	if (count != matrix[bestA][bestB]) {
		throw std::logic_error("DDT witness mismatch");
	}
}

void analyze(const Table& box) {
	Table inv = inverse(box);
	std::cout << "inverse:" << std::hex;
	for (int x : inv) {
		std::cout << ' ' << x;
	}
	std::cout << std::dec << '\n';
	std::array<std::uint16_t, 4> lut{};
	int boxDegree = 0;
	for (int i = 0; i < 4; ++i) {
		Table values = coordinate(box, i);
		Table coefficients = anf(values);
		int degree = 0, count = 0;
		std::cout << 'S' << i << " = ";
		for (int m = 0; m < 16; ++m) {
			if (coefficients[m]) {
				if (count++) {
					std::cout << " ^ ";
				}
				printMonomial(m);
				degree = std::max(degree, weight(m));
			}
		}
		if (!count) {
			std::cout << '0';
		}
		boxDegree = std::max(boxDegree, degree);
		Affine nearest = nearestAffine(values);
		std::cout << "\ndegree=" << degree << " terms=" << count << " NL=" << nearest.distance
			<< " affine_mask=" << nearest.mask << " constant=" << nearest.constant << '\n';
		for (int x = 0; x < 16; ++x) {
			if (evaluate(coefficients, x) != values[x]) {
				throw std::logic_error("ANF mismatch");
			}
			lut[i] |= static_cast<std::uint16_t>(values[x] << x);
		}
		std::cout << "LUT=" << std::hex << std::setw(4) << std::setfill('0') << lut[i]
			<< std::dec << std::setfill(' ') << '\n';
	}
	std::cout << "box degree=" << boxDegree << "\nLUT check\n";
	for (int x = 0; x < 16; ++x) {
		int y = 0;
		for (int i = 0; i < 4; ++i) {
			y |= ((lut[i] >> x) & 1) << i;
		}
		std::cout << std::hex << x << " -> " << y << '\n';
		if (y != box[x] || inv[y] != x) {
			std::cerr << "address=" << std::bitset<4>(x) << " expected=" << std::bitset<4>(box[x])
				<< " actual=" << std::bitset<4>(y) << " word=" << y << '\n';
			throw std::logic_error("LUT mismatch");
		}
	}
	std::cout << std::dec;
	printDdt(box);
}

int main() {
	std::cout << std::uppercase << "PRESENT\n";
	analyze(s);
	Table affine{};
	for (int x = 0; x < 16; ++x) {
		affine[x] = x ^ 1;
	}
	std::cout << "\nAffine box\n";
	analyze(affine);
}