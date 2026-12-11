#include <iostream>
#include <vector>
#include <memory>
namespace geo {
template <typename T>
class Point final {
public:
    constexpr Point(T x, T y) noexcept : x_(x), y_(y) {}
    [[nodiscard]] T norm2() const { return x_ * x_ + y_ * y_; }
    virtual ~Point() = default;
private:
    T x_, y_;
};
}  // namespace geo
using namespace std;
auto make() -> std::unique_ptr<geo::Point<double>> {
    return std::make_unique<geo::Point<double>>(1.0, 2.5);
}
int main() {
    std::vector<int> v{1, 2, 3};
    for (auto& x : v) x *= 2;
    auto lam = [&v](int k) mutable { return v.size() + k; };
    std::cout << "size: " << lam(1) << std::endl;
    const char* raw = R"(raw\nstring)";
    bool ok = nullptr == nullptr && true;
    static_assert(sizeof(int) >= 4, "int too small");
    return ok ? 0 : 1;
}
