#include <stdio.h>
#include <stdlib.h>
#include <time.h>

typedef struct
{
	unsigned int digit[80]; // 存储二进制 digits（低位在前）
	int length;            // 有效位数
} BigInt;

// 全局常量定义
BigInt big_zero = {{0}, 1};
BigInt big_one = {{1}, 1};
BigInt big_two = {{2}, 1};
BigInt big_three = {{3}, 1};
BigInt big_four = {{4}, 1};

// 函数声明
int getEffectiveLength(BigInt num);
int is_greater(BigInt x, BigInt y);
int is_equal(BigInt x, BigInt y);
BigInt left_shift(BigInt x, int y);
BigInt right_shift(BigInt x, int y);
BigInt binary_add(BigInt x, BigInt y);
BigInt binary_sub(BigInt x, BigInt y);
BigInt binary_mult(BigInt x, BigInt y);
BigInt binary_mod(BigInt x, BigInt y);
int get_bit(BigInt num, int pos);
void randomBigNum(BigInt *num, int bitLength);
int small_prime_test(BigInt n);
int is_probably_prime(BigInt n);
void generate_big_prime(int bit_length);
void print_hex(BigInt num);
void set_big_int(BigInt *num, unsigned int value);

// 设置大整数值 - 修改版：去除memset
void set_big_int(BigInt *num, unsigned int value) {
	int i;
	for (i = 0; i < 80; i++) {
		num->digit[i] = 0;
	}
	num->digit[0] = value;
	num->length = 1;
}

// 获取有效长度（优化版）
int getEffectiveLength(BigInt num) {
	int i;
	for (i = 79; i >= 0; i--) {
		if (num.digit[i] != 0) return i + 1;
	}
	return 1;
}

// 比较两个大整数大小
int is_greater(BigInt x, BigInt y) {
	if (x.length != y.length) return x.length > y.length;
	int i;
	for (i = x.length - 1; i >= 0; i--) {
		if (x.digit[i] > y.digit[i]) return 1;
		if (x.digit[i] < y.digit[i]) return 0;
	} 
	return 0;
}

// 判断两个大整数是否相等
int is_equal(BigInt x, BigInt y) {
	if (x.length != y.length) return 0;
	int i;
	for (i = 0; i < x.length; i++) {
		if (x.digit[i] != y.digit[i]) return 0;
	}
	return 1;
}

// 左移函数（优化版）
BigInt left_shift(BigInt num, int shift) {
	if (shift == 0) return num;
	if (shift < 0) return right_shift(num, -shift);
	
	BigInt result = big_zero;
	int word_shift = shift / 32;
	int bit_shift = shift % 32;
	int i;
	
	for (i = 0; i < num.length && i + word_shift < 80; i++) {
		int target_idx = i + word_shift;
		result.digit[target_idx] |= num.digit[i] << bit_shift;
		
		if (bit_shift > 0 && target_idx + 1 < 80) {
			result.digit[target_idx + 1] |= num.digit[i] >> (32 - bit_shift);
		}
	}
	
	result.length = getEffectiveLength(result);
	if (result.length >= 80) result.length = 79;
	return result;
}

// 右移函数（优化版）
BigInt right_shift(BigInt num, int shift) {
	if (shift == 0) return num;
	if (shift < 0) return left_shift(num, -shift);
	
	BigInt result = big_zero;
	int word_shift = shift / 32;
	int bit_shift = shift % 32;
	int i;
	
	if (word_shift >= num.length) return big_zero;
	
	for (i = word_shift; i < num.length; i++) {
		int target_idx = i - word_shift;
		if (target_idx >= 80) break;
		
		result.digit[target_idx] |= num.digit[i] >> bit_shift;
		
		if (bit_shift > 0 && i + 1 < num.length && target_idx < 79) {
			result.digit[target_idx] |= num.digit[i + 1] << (32 - bit_shift);
		}
	}
	
	result.length = getEffectiveLength(result);
	return result;
}

// 加法（优化版）
BigInt binary_add(BigInt x, BigInt y) {
	BigInt res = big_zero;
	unsigned long long carry = 0;
	int max_len = (x.length > y.length) ? x.length : y.length;
	int i;
	
	for (i = 0; i < max_len && i < 80; i++) {
		unsigned long long sum = carry;
		if (i < x.length) sum += x.digit[i];
		if (i < y.length) sum += y.digit[i];
		res.digit[i] = (unsigned int)(sum & 0xFFFFFFFF);
		carry = sum >> 32;
	}
	
	if (carry > 0 && i < 80) {
		res.digit[i] = (unsigned int)carry;
		res.length = i + 1;
	} else {
		res.length = i;
	}
	
	res.length = getEffectiveLength(res);
	return res;
}

// 减法（安全版）
BigInt binary_sub(BigInt x, BigInt y) {
	if (is_equal(x, y)) return big_zero;
	if (!is_greater(x, y)) return big_zero;
	
	BigInt res = big_zero;
	long long borrow = 0;
	int i;
	
	for (i = 0; i < x.length; i++) {
		long long x_val = x.digit[i];
		long long y_val = (i < y.length) ? y.digit[i] : 0;
		long long diff = x_val - y_val - borrow;
		
		if (diff < 0) {
			diff += (1LL << 32);
			borrow = 1;
		} else {
			borrow = 0;
		}
		
		res.digit[i] = (unsigned int)diff;
	}
	
	res.length = getEffectiveLength(res);
	return res;
}

// 乘法（优化版）
BigInt binary_mult(BigInt x, BigInt y) {
	BigInt res = big_zero;
	int i, j;
	
	for (i = 0; i < x.length && i < 80; i++) {
		unsigned long long carry = 0;
		for (j = 0; j < y.length && i + j < 80; j++) {
			unsigned long long product = (unsigned long long)x.digit[i] * y.digit[j];
			unsigned long long sum = product + res.digit[i + j] + carry;
			res.digit[i + j] = (unsigned int)(sum & 0xFFFFFFFF);
			carry = sum >> 32;
		}
		
		int pos = i + y.length;
		while (carry > 0 && pos < 80) {
			unsigned long long sum = (unsigned long long)res.digit[pos] + carry;
			res.digit[pos] = (unsigned int)(sum & 0xFFFFFFFF);
			carry = sum >> 32;
			pos++;
		}
	}
	
	res.length = getEffectiveLength(res);
	return res;
}

// 快速模运算（针对小除数）
BigInt binary_mod_fast(BigInt x, unsigned int small_y) {
	if (small_y == 0 || small_y == 1) return big_zero;
	
	unsigned long long remainder = 0;
	int i;
	
	for (i = x.length - 1; i >= 0; i--) {
		remainder = (remainder << 32) | x.digit[i];
		remainder %= small_y;
	}
	
	BigInt result = big_zero;
	result.digit[0] = (unsigned int)remainder;
	result.length = 1;
	return result;
}

// 模运算（改进版）
BigInt binary_mod(BigInt x, BigInt y) {
	if (is_equal(y, big_zero) || is_equal(y, big_one)) return big_zero;
	if (is_equal(x, y)) return big_zero;
	if (!is_greater(x, y)) return x;
	
	// 对小除数使用快速算法
	if (y.length == 1 && y.digit[0] > 1) {
		return binary_mod_fast(x, y.digit[0]);
	}
	
	BigInt remainder = x;
	BigInt divisor = y;
	
	// 使用二进制除法算法
	int shift = 0;
	BigInt temp = divisor;
	
	// 找到最大移位
	while (!is_greater(temp, remainder) && shift < 1024) {
		temp = left_shift(temp, 1);
		shift++;
	}
	
	// 回退一位
	if (is_greater(temp, remainder)) {
		shift--;
		temp = right_shift(temp, 1);
	}
	
	// 执行除法
	while (shift >= 0) {
		if (!is_greater(temp, remainder)) {
			remainder = binary_sub(remainder, temp);
		}
		temp = right_shift(temp, 1);
		shift--;
		
		if (is_equal(remainder, big_zero)) break;
	}
	
	remainder.length = getEffectiveLength(remainder);
	return remainder;
}

// 获取特定位的值
int get_bit(BigInt num, int pos) {
	int word_index = pos / 32;
	int bit_index = pos % 32;
	
	if (word_index >= num.length || word_index >= 80) {
		return 0;
	}
	
	return (num.digit[word_index] >> bit_index) & 1;
}

// 分解 n-1 = 2^k * q
void factor_n_minus_1(BigInt n, int *k, BigInt *q) {
	BigInt n_minus_1 = binary_sub(n, big_one);
	*k = 0;
	*q = n_minus_1;
	
	while ((q->digit[0] & 1) == 0) {
		*q = right_shift(*q, 1);
		(*k)++;
	}
}

// 优化的模幂运算
BigInt modular_power(BigInt base, BigInt exponent, BigInt modulus) {
	if (is_equal(modulus, big_one)) return big_zero;
	
	BigInt result = big_one;
	BigInt temp_base = binary_mod(base, modulus);
	int i, j;
	
	for (i = 0; i < exponent.length; i++) {
		unsigned int exp_word = exponent.digit[i];
		for (j = 0; j < 32; j++) {
			if (exp_word & 1) {
				result = binary_mult(result, temp_base);
				result = binary_mod(result, modulus);
			}
			temp_base = binary_mult(temp_base, temp_base);
			temp_base = binary_mod(temp_base, modulus);
			exp_word >>= 1;
		}
	}
	
	return result;
}

// Miller-Rabin 素性测试（优化版）
int primality_test(BigInt n, BigInt test_base) {
	if (is_equal(test_base, n)) return 1;
	
	// 如果能被整除，是合数
	BigInt mod_result = binary_mod(n, test_base);
	if (is_equal(mod_result, big_zero)) {
		return 0;
	}
	
	// 分解 n-1 = 2^k * q
	int k;
	BigInt q;
	factor_n_minus_1(n, &k, &q);
	
	BigInt n_minus_1 = binary_sub(n, big_one);
	
	// 计算 test_base^q mod n
	BigInt current = modular_power(test_base, q, n);
	
	// 第一次检查
	if (is_equal(current, big_one) || is_equal(current, n_minus_1)) {
		return 1;
	}
	
	// 平方检查
	int i;
	for (i = 1; i < k; i++) {
		current = binary_mult(current, current);
		current = binary_mod(current, n);
		
		if (is_equal(current, n_minus_1)) {
			return 1;
		}
		if (is_equal(current, big_one)) {
			return 0; // 发现非平凡平方根
		}
	}
	
	return 0;
}

// 生成随机大数（改进版）
void randomBigNum(BigInt *num, int bitLength) {
	if (bitLength < 2) bitLength = 2;
	if (bitLength > 2560) bitLength = 2560; // 最大支持2560位
	
	int arrayLength = (bitLength + 31) / 32;
	if (arrayLength > 80) arrayLength = 80;
	
	*num = big_zero;
	int i;
	
	// 填充随机位
	for (i = 0; i < arrayLength; i++) {
		num->digit[i] = (unsigned int)rand();
		if (i < arrayLength - 1) {
			num->digit[i] ^= ((unsigned int)rand() << 16);
		}
	}
	
	// 设置最高位确保位数
	if (arrayLength > 0) {
		int bits_in_last = bitLength % 32;
		if (bits_in_last == 0) bits_in_last = 32;
		unsigned int mask = (1u << (bits_in_last - 1)) - 1;
		num->digit[arrayLength - 1] &= mask;
		num->digit[arrayLength - 1] |= (1u << (bits_in_last - 1));
	}
	
	// 确保是奇数
	num->digit[0] |= 1;
	
	num->length = getEffectiveLength(*num);
}

// 小素数测试
int small_prime_test(BigInt n) {
	unsigned int small_primes[] = {
		2, 3, 5, 7, 11, 13, 17, 19, 23, 29,
		31, 37, 41, 43, 47, 53, 59, 61, 67, 71,
		73, 79, 83, 89, 97, 101, 103, 107, 109, 113,
		127, 131, 137, 139, 149, 151, 157, 163, 167, 173
	};
	
	int prime_count = sizeof(small_primes) / sizeof(small_primes[0]);
	int i;
	
	for (i = 0; i < prime_count; i++) {
		if (n.length == 1 && n.digit[0] == small_primes[i]) return 1;
		
		BigInt mod_result = binary_mod_fast(n, small_primes[i]);
		if (is_equal(mod_result, big_zero)) {
			return 0;
		}
	}
	
	return 1;
}

// 生成随机测试基
BigInt generate_random_base(BigInt n) {
	BigInt a;
	BigInt n_minus_3 = binary_sub(n, big_three);
	
	do {
		// 生成比n小的随机数
		randomBigNum(&a, (n.length - 1) * 32);
		a = binary_mod(a, n_minus_3);
		a = binary_add(a, big_two);
		
	} while (is_greater(a, n) || is_equal(a, big_zero) || is_equal(a, big_one));
	
	return a;
}

// 概率素性测试
int is_probably_prime(BigInt n) {
	// 特殊情况处理
	if (is_equal(n, big_one)) return 0;
	if (is_equal(n, big_two) || is_equal(n, big_three)) return 1;
	
	// 小素数筛查
	if (!small_prime_test(n)) {
		return 0;
	}
	
	// 根据位数确定测试轮数
	int rounds;
	if (n.length * 32 <= 256) rounds = 5;
	else if (n.length * 32 <= 512) rounds = 7;
	else rounds = 10;
	
	// 多轮 Miller-Rabin 测试
	int i;
	for (i = 0; i < rounds; i++) {
		BigInt a = generate_random_base(n);
		if (!primality_test(n, a)) {
			return 0;
		}
	}
	
	return 1;
}

// 打印十六进制
void print_hex(BigInt num) {
	int i;
	for (i = num.length - 1; i >= 0; i--) {
		printf("%08X", num.digit[i]);
	}
	printf("\n");
}

// ============== 核心功能实现 ==============

// 1. 打印10个测试基及其结果的Miller-Rabin测试
int miller_rabin_test_with_details(BigInt n) {
	// 特殊情况处理
	if (is_equal(n, big_one)) {
		printf("1不是素数\n");
		return 0;
	}
	if (is_equal(n, big_two) || is_equal(n, big_three)) {
		printf("2和3是素数\n");
		return 1;
	}
	
	printf("开始Miller-Rabin测试，使用10个随机测试基：\n");
	printf("================================================================\n");
	
	// 小素数筛查
	if (!small_prime_test(n)) {
		printf("小素数筛查未通过，不是素数\n");
		return 0;
	}
	
	// 固定使用10轮测试
	int rounds = 10;
	int all_passed = 1;
	int i;
	
	for (i = 0; i < rounds; i++) {
		BigInt a = generate_random_base(n);
		
		printf("测试基 %2d (16进制): ", i + 1);
		print_hex(a);
		
		int result = primality_test(n, a);
		
		printf("测试结果: %s\n", result ? "通过" : "未通过");
		printf("----------------------------------------------------------------\n");
		
		if (!result) {
			all_passed = 0;
		}
	}
	
	printf("最终结论: %s\n", all_passed ? "可能是素数" : "不是素数");
	printf("================================================================\n");
	
	return all_passed;
}

// 2. 从十六进制字符串创建大整数
BigInt create_bigint_from_hex(const char* hex_str) {
	BigInt result = big_zero;
	
	// 手动计算字符串长度
	int len = 0;
	while (hex_str[len] != '\0') {
		len++;
	}
	
	int word_count = 0;
	
	// 从字符串末尾开始处理，每8个字符一个word
	int pos = len;
	while (pos > 0) {
		int chunk_size = (pos >= 8) ? 8 : pos;
		int start_pos = pos - chunk_size;
		
		// 手动复制块数据
		char chunk[9];
		int j;
		for (j = 0; j < chunk_size; j++) {
			chunk[j] = hex_str[start_pos + j];
		}
		chunk[chunk_size] = '\0';
		
		unsigned int value = 0;
		
		// 手动解析十六进制
		for (j = 0; j < chunk_size; j++) {
			char c = chunk[j];
			value *= 16;
			if (c >= '0' && c <= '9') {
				value += c - '0';
			} else if (c >= 'A' && c <= 'F') {
				value += c - 'A' + 10;
			} else if (c >= 'a' && c <= 'f') {
				value += c - 'a' + 10;
			}
		}
		
		result.digit[word_count] = value;
		word_count++;
		
		pos -= chunk_size;
	}
	
	result.length = word_count;
	return result;
}

// 3. 生成并保存素数到文件
void generate_and_save_prime(int bit_length) {
	if (bit_length < 8) bit_length = 8;
	if (bit_length > 2560) bit_length = 2560;
	
	printf("开始生成%d位大素数...\n", bit_length);
	int attempts = 0;
	clock_t start = clock();
	
	BigInt candidate;
	
	do {
		attempts++;
		if (attempts % 100 == 0) {
			printf("已尝试 %d 次\n", attempts);
		}
		
		randomBigNum(&candidate, bit_length);
		
		// 小素数筛查（使用40个小素数）
		if (!small_prime_test(candidate)) continue;
		
		// Miller-Rabin 测试
		if (is_probably_prime(candidate)) {
			double time_used = (double)(clock() - start) / CLOCKS_PER_SEC;
			
			printf("\n*** 找到素数！ ***\n");
			printf("尝试次数: %d\n", attempts);
			printf("总用时: %.2f 秒\n", time_used);
			printf("位数: %d bits\n", bit_length);
			printf("素数(十六进制): ");
			print_hex(candidate);
			
			// 保存到文件
			FILE* file = fopen("prime_output.txt", "w");
			if (file) {
				fprintf(file, "大素数生成结果\n");
				fprintf(file, "===============\n");
				fprintf(file, "尝试次数: %d\n", attempts);
				fprintf(file, "生成用时: %.2f 秒\n", time_used);
				fprintf(file, "位数: %d bits\n", bit_length);
				fprintf(file, "素数(十六进制): ");
				
				// 逐个字写入十六进制
				int i;
				for (i = candidate.length - 1; i >= 0; i--) {
					fprintf(file, "%08X", candidate.digit[i]);
				}
				fprintf(file, "\n");
				
				fclose(file);
				printf("素数已保存到文件: prime_output.txt\n");
			} else {
				printf("错误: 无法打开文件 prime_output.txt 进行写入\n");
			}
			
			break;
		}
		
		// 超时检查（5分钟）
		if ((double)(clock() - start) / CLOCKS_PER_SEC > 300) {
			printf("超时！5分钟内未找到素数\n");
			break;
		}
		
	} while (1);
}

// 主菜单
void display_menu() {
	printf("\n============ Miller-Rabin 素数测试与生成 ============\n");
	printf("1. 测试给定大数是否是素数\n");
	printf("2. 生成随机大素数\n");
	printf("3. 退出\n");
	printf("==================================================\n");
	printf("请选择功能 (1-3): ");
}

int main() {
	srand((unsigned int)time(NULL));
	
	int choice;
	
	do {
		display_menu();
		scanf("%d", &choice);
		
		switch (choice) {
			case 1: {
			// 测试给定大数
			char hex_input[2048];
			printf("\n请输入要测试的大数（十六进制，无需0x前缀）: ");
			scanf("%s", hex_input);
			
			BigInt test_num = create_bigint_from_hex(hex_input);
			
			printf("\n测试大数: ");
			print_hex(test_num);
			printf("位数: %d bits\n", test_num.length * 32);
			
			miller_rabin_test_with_details(test_num);
			break;
		}
			
			case 2: {
				// 生成随机大素数
				int bit_length;
				printf("\n请输入要生成的素数位数 (推荐128-1024): ");
				scanf("%d", &bit_length);
				
				generate_and_save_prime(bit_length);
				break;
			}
			
		case 3:
			printf("\n程序退出。\n");
			break;
			
		default:
			printf("\n无效选择，请重新输入。\n");
			break;
		}
		
		if (choice != 3) {
			printf("\n按Enter键继续...");
			getchar(); // 清除输入缓冲区
			getchar(); // 等待用户按键
		}
		
	} while (choice != 3);
	
	return 0;
}
