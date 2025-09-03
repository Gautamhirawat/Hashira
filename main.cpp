#include <iostream>
#include <fstream>
#include <sstream>
#include <string>
#include <map>
#include <vector>
#include <algorithm>

using namespace std;

struct Root {
    int base;
    string value;
};

// ---------------- BIG INTEGER UTILS ----------------

string addStrings(const string &a, const string &b) {
    string res = "";
    int carry = 0, i = a.size() - 1, j = b.size() - 1;
    while (i >= 0 || j >= 0 || carry) {
        int sum = carry;
        if (i >= 0) sum += a[i--] - '0';
        if (j >= 0) sum += b[j--] - '0';
        res.push_back((sum % 10) + '0');
        carry = sum / 10;
    }
    reverse(res.begin(), res.end());
    return res;
}

string subStrings(const string &a, const string &b) {
    // assumes a >= b
    string res = "";
    int borrow = 0, i = a.size() - 1, j = b.size() - 1;
    while (i >= 0) {
        int diff = (a[i] - '0') - borrow;
        if (j >= 0) diff -= (b[j--] - '0');
        if (diff < 0) {
            diff += 10;
            borrow = 1;
        } else borrow = 0;
        res.push_back(diff + '0');
        i--;
    }
    while (res.size() > 1 && res.back() == '0') res.pop_back();
    reverse(res.begin(), res.end());
    return res;
}

string multiplyStringInt(const string &a, int b) {
    if (b == 0 || a == "0") return "0";
    int carry = 0;
    string res = "";
    for (int i = a.size() - 1; i >= 0; i--) {
        int prod = (a[i] - '0') * b + carry;
        res.push_back((prod % 10) + '0');
        carry = prod / 10;
    }
    while (carry) {
        res.push_back((carry % 10) + '0');
        carry /= 10;
    }
    reverse(res.begin(), res.end());
    return res;
}

string multiplyStrings(const string &a, const string &b) {
    if (a == "0" || b == "0") return "0";
    vector<int> res(a.size() + b.size(), 0);
    for (int i = a.size() - 1; i >= 0; i--) {
        for (int j = b.size() - 1; j >= 0; j--) {
            int mul = (a[i] - '0') * (b[j] - '0');
            int sum = mul + res[i + j + 1];
            res[i + j + 1] = sum % 10;
            res[i + j] += sum / 10;
        }
    }
    string s = "";
    for (int num : res) {
        if (!(s.empty() && num == 0)) s.push_back(num + '0');
    }
    return s.empty() ? "0" : s;
}

string baseToDecimal(const string &val, int base) {
    string result = "0";
    for (char c : val) {
        int digit;
        if (c >= '0' && c <= '9') digit = c - '0';
        else if (c >= 'a' && c <= 'z') digit = 10 + (c - 'a');
        else if (c >= 'A' && c <= 'Z') digit = 10 + (c - 'A');
        else digit = 0;

        result = multiplyStringInt(result, base);
        result = addStrings(result, to_string(digit));
    }
    return result;
}

// ---------------- POLYNOMIAL EXPANSION ----------------

// handle sign: coeffs can be negative
struct BigCoeff {
    string val; // absolute value as string
    bool neg;
};

string normalize(const string &s) {
    string t = s;
    t.erase(0, min(t.find_first_not_of('0'), t.size()-1));
    return t;
}

vector<BigCoeff> expandPolynomial(const vector<string> &roots) {
    vector<BigCoeff> coeffs = {{"1", false}}; // start with 1

    for (auto &root : roots) {
        vector<BigCoeff> newCoeffs(coeffs.size() + 1, {"0", false});
        for (size_t i = 0; i < coeffs.size(); i++) {
            // (x - root): multiply coeffs[i] * -root
            string term = multiplyStrings(coeffs[i].val, root);
            bool neg = !coeffs[i].neg; // flip sign
            if (newCoeffs[i].val == "0") {
                newCoeffs[i] = {term, neg};
            } else {
                if (newCoeffs[i].neg == neg) {
                    newCoeffs[i].val = addStrings(newCoeffs[i].val, term);
                } else {
                    // subtract smaller from larger
                    if (newCoeffs[i].val.size() > term.size() ||
                        (newCoeffs[i].val.size() == term.size() && newCoeffs[i].val >= term)) {
                        newCoeffs[i].val = subStrings(newCoeffs[i].val, term);
                        // keep sign
                    } else {
                        newCoeffs[i].val = subStrings(term, newCoeffs[i].val);
                        newCoeffs[i].neg = neg;
                    }
                }
            }

            // coeffs[i] for x^(i+1)
            if (newCoeffs[i+1].val == "0") {
                newCoeffs[i+1] = coeffs[i];
            } else {
                if (newCoeffs[i+1].neg == coeffs[i].neg) {
                    newCoeffs[i+1].val = addStrings(newCoeffs[i+1].val, coeffs[i].val);
                } else {
                    if (newCoeffs[i+1].val.size() > coeffs[i].val.size() ||
                        (newCoeffs[i+1].val.size() == coeffs[i].val.size() && newCoeffs[i+1].val >= coeffs[i].val)) {
                        newCoeffs[i+1].val = subStrings(newCoeffs[i+1].val, coeffs[i].val);
                    } else {
                        newCoeffs[i+1].val = subStrings(coeffs[i].val, newCoeffs[i+1].val);
                        newCoeffs[i+1].neg = coeffs[i].neg;
                    }
                }
            }
        }
        coeffs = newCoeffs;
    }
    return coeffs;
}

// ---------------- MAIN ----------------
int main() {
    ifstream file("data.json");
    stringstream buffer;
    buffer << file.rdbuf();
    string json = buffer.str();

    map<int, Root> roots;
    size_t pos = 0;
    int index = 1;

    while ((pos = json.find("\"base\"", pos)) != string::npos) {
        size_t colon = json.find(":", pos);
        size_t q1 = json.find("\"", colon + 1);
        size_t q2 = json.find("\"", q1 + 1);
        string baseStr = json.substr(q1 + 1, q2 - q1 - 1);

        pos = json.find("\"value\"", pos);
        colon = json.find(":", pos);
        q1 = json.find("\"", colon + 1);
        q2 = json.find("\"", q1 + 1);
        string valueStr = json.substr(q1 + 1, q2 - q1 - 1);

        roots[index++] = {stoi(baseStr), valueStr};
        pos = q2;
    }

    vector<string> nums;
    for (auto &r : roots) {
        string num = baseToDecimal(r.second.value, r.second.base);
        nums.push_back(num);
        cout << "Root " << r.first << " = " << num << endl;
    }

    auto coeffs = expandPolynomial(nums);

    cout << "\nPolynomial: ";
    for (int i = coeffs.size()-1; i >= 0; i--) {
        if (coeffs[i].val == "0") continue;
        if (coeffs[i].neg) cout << "-";
        cout << coeffs[i].val;
        if (i > 0) cout << "x^" << i << " + ";
    }
    cout << endl;

    return 0;
}
