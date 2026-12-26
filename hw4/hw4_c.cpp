#include <array>
#include <bitset>
#include <cstdint>
#include <iomanip>
#include <iostream>
#include <stdexcept>
#include <string>

using Signals = std::array<int, 5>;

struct Instruction {
	const char* name;
	char format;
	int opcode;
	int funct3;
	int funct7;
	Signals signals;
};

const Instruction instructions[] = {
	{"ADD", 'R', 0x33, 0, 0x00, {1, 0, 0, 0, 0}},
	{"SUB", 'R', 0x33, 0, 0x20, {1, 0, 0, 0, 0}},
	{"AND", 'R', 0x33, 7, 0x00, {1, 0, 0, 0, 0}},
	{"OR", 'R', 0x33, 6, 0x00, {1, 0, 0, 0, 0}},
	{"ADDI", 'I', 0x13, 0, -1, {1, 0, 0, 1, 0}},
	{"LW", 'I', 0x03, 2, -1, {1, 1, 0, 1, 0}},
	{"SW", 'S', 0x23, 2, -1, {0, 0, 1, 1, 0}},
	{"BEQ", 'B', 0x63, 0, -1, {0, 0, 0, 0, 1}}
};

int field(std::uint32_t word, int low, int width) {
	return (word >> low) & ((std::uint32_t(1) << width) - 1);
}

int signExtend(int value, int width) {
	if (value & (1 << (width - 1))) {
		return value - (1 << width);
	}
	return value;
}

const Instruction* decode(std::uint32_t word) {
	int opcode = field(word, 0, 7);
	int funct3 = field(word, 12, 3);
	int funct7 = field(word, 25, 7);
	for (const auto& inst : instructions) {
		if (inst.opcode == opcode && inst.funct3 == funct3 &&
			(inst.funct7 == -1 || inst.funct7 == funct7)) {
			return &inst;
		}
	}
	return nullptr;
}

Signals circuit(std::uint32_t word) {
	const std::array<std::uint16_t, 4> lut = {0xBBBB, 0x1111, 0x0404, 0x0707};
	int address = field(word, 4, 3);
	Signals result{};
	for (int i = 0; i < 4; ++i) {
		result[i] = (lut[i] >> address) & 1;
	}
	result[4] = field(word, 6, 1);
	return result;
}

int immediate(std::uint32_t word, char format) {
	if (format == 'I') {
		return signExtend(field(word, 20, 12), 12);
	}
	if (format == 'S') {
		return signExtend((field(word, 25, 7) << 5) | field(word, 7, 5), 12);
	}
	if (format == 'B') {
		int value = (field(word, 31, 1) << 12) | (field(word, 7, 1) << 11) |
			(field(word, 25, 6) << 5) | (field(word, 8, 4) << 1);
		return signExtend(value, 13);
	}
	return 0;
}

void printSignals(const Signals& signals) {
	for (int value : signals) {
		std::cout << value;
	}
	std::cout << '\n';
}

void verify() {
	int checked = 0;
	for (const auto& inst : instructions) {
		for (int f7 = 0; f7 < 128; ++f7) {
			if (inst.funct7 != -1 && inst.funct7 != f7) {
				continue;
			}
			std::uint32_t word = (std::uint32_t(f7) << 25) |
				(std::uint32_t(inst.funct3) << 12) | inst.opcode;
			if (decode(word) != &inst || circuit(word) != inst.signals) {
				throw std::logic_error("Decoder mismatch");
			}
			++checked;
		}
		std::cout << inst.name << ' ';
		printSignals(inst.signals);
	}
	std::cout << "Verified field combinations: " << checked << '\n';
}

void printInstruction(std::uint32_t word) {
	const Instruction* inst = decode(word);
	if (!inst) {
		throw std::runtime_error("Unsupported instruction");
	}
	int rd = field(word, 7, 5);
	int rs1 = field(word, 15, 5);
	int rs2 = field(word, 20, 5);
	std::cout << "word=0x" << std::hex << std::uppercase << std::setw(8) << std::setfill('0') << word
		<< std::dec << std::setfill(' ') << '\n';
	std::cout << "opcode=" << std::bitset<7>(field(word, 0, 7))
		<< " funct3=" << std::bitset<3>(field(word, 12, 3)) << '\n';
	std::cout << "format=" << inst->format << " rs1=x" << rs1;
	if (inst->format == 'R' || inst->format == 'I') {
		std::cout << " rd=x" << rd;
	}
	if (inst->format != 'I') {
		std::cout << " rs2=x" << rs2;
	}
	if (inst->format == 'R') {
		std::cout << " funct7=" << std::bitset<7>(field(word, 25, 7));
	} else {
		std::cout << " imm=" << immediate(word, inst->format);
	}
	std::cout << '\n' << inst->name << ' ';
	if (inst->format == 'R') {
		std::cout << 'x' << rd << ", x" << rs1 << ", x" << rs2;
	} else if (inst->opcode == 0x03) {
		std::cout << 'x' << rd << ", " << immediate(word, 'I') << "(x" << rs1 << ')';
	} else if (inst->format == 'I') {
		std::cout << 'x' << rd << ", x" << rs1 << ", " << immediate(word, 'I');
	} else if (inst->format == 'S') {
		std::cout << 'x' << rs2 << ", " << immediate(word, 'S') << "(x" << rs1 << ')';
	} else {
		std::cout << 'x' << rs1 << ", x" << rs2 << ", " << immediate(word, 'B');
	}
	std::cout << "\nsignals=";
	printSignals(circuit(word));
}

int main(int argc, char** argv) {
	try {
		if (argc > 2) {
			throw std::runtime_error("Usage: c [hex instruction]");
		}
		verify();
		std::uint32_t word = 0x00832283;
		if (argc == 2) {
			std::string text = argv[1];
			std::size_t end;
			unsigned long long value = std::stoull(text, &end, 16);
			if (end != text.size() || value > 0xFFFFFFFFu || text.find('-') != std::string::npos) {
				throw std::runtime_error("Invalid instruction word");
			}
			word = static_cast<std::uint32_t>(value);
		}
		printInstruction(word);
	} catch (const std::exception& e) {
		std::cerr << "Error: " << e.what() << '\n';
		return 1;
	}
}