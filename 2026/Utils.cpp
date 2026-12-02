#include "Utils.h"

#include <windows.h>
#include <winhttp.h>

#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <iomanip>
#include <sstream>
#include <stdexcept>

namespace {
class InternetHandle {
public:
    explicit InternetHandle(HINTERNET handle) : handle_(handle) {
        if (!handle_) throw std::runtime_error("WinHTTP request initialization failed: " + std::to_string(GetLastError()));
    }
    ~InternetHandle() { WinHttpCloseHandle(handle_); }
    InternetHandle(const InternetHandle&) = delete;
    InternetHandle& operator=(const InternetHandle&) = delete;
    operator HINTERNET() const { return handle_; }
private:
    HINTERNET handle_;
};

std::string trim(const std::string& value) {
    const auto first = value.find_first_not_of(" \t\r\n");
    return first == std::string::npos ? "" : value.substr(first, value.find_last_not_of(" \t\r\n") - first + 1);
}

std::string sessionCookie() {
    const char* session = std::getenv("AOC_SESSION_COOKIE");
    if (session && *session) return session;

    std::ifstream env(std::filesystem::path(AOC_PROJECT_DIR).parent_path() / ".env");
    std::string line;
    while (std::getline(env, line)) {
        line = trim(line);
        if (line.empty() || line[0] == '#') continue;
        const auto equals = line.find('=');
        if (equals == std::string::npos || trim(line.substr(0, equals)) != "AOC_SESSION_COOKIE") continue;
        std::string value = trim(line.substr(equals + 1));
        if (value.size() >= 2 && ((value.front() == '"' && value.back() == '"') ||
                                  (value.front() == '\'' && value.back() == '\''))) {
            value = value.substr(1, value.size() - 2);
        }
        if (!value.empty()) return value;
    }
    throw std::runtime_error("AOC_SESSION_COOKIE not found in environment variables or root .env");
}

std::string downloadInput(const int day) {
    const std::string cookie = sessionCookie();
    if (cookie.find_first_not_of("0123456789abcdefABCDEF") != std::string::npos)
        throw std::runtime_error("AOC_SESSION_COOKIE must be a hexadecimal session token");

    const InternetHandle session(WinHttpOpen(L"AdventOfCode-2026-C++", WINHTTP_ACCESS_TYPE_DEFAULT_PROXY,
                                       WINHTTP_NO_PROXY_NAME, WINHTTP_NO_PROXY_BYPASS, 0));
    const InternetHandle connection(WinHttpConnect(session, L"adventofcode.com", INTERNET_DEFAULT_HTTPS_PORT, 0));
    const std::wstring path = L"/2026/day/" + std::to_wstring(day) + L"/input";
    const InternetHandle request(WinHttpOpenRequest(connection, L"GET", path.c_str(), nullptr,
                                              WINHTTP_NO_REFERER, WINHTTP_DEFAULT_ACCEPT_TYPES, WINHTTP_FLAG_SECURE));
    const std::wstring header = L"Cookie: session=" + std::wstring(cookie.begin(), cookie.end());
    if (!WinHttpSendRequest(request, header.c_str(), static_cast<DWORD>(-1L), WINHTTP_NO_REQUEST_DATA, 0, 0, 0) ||
        !WinHttpReceiveResponse(request, nullptr))
        throw std::runtime_error("Input request failed: " + std::to_string(GetLastError()));

    DWORD status = 0, statusSize = sizeof(status);
    if (!WinHttpQueryHeaders(request, WINHTTP_QUERY_STATUS_CODE | WINHTTP_QUERY_FLAG_NUMBER,
                             WINHTTP_HEADER_NAME_BY_INDEX, &status, &statusSize, WINHTTP_NO_HEADER_INDEX))
        throw std::runtime_error("Cannot read HTTP status: " + std::to_string(GetLastError()));
    if (status != 200) throw std::runtime_error("Input request returned HTTP " + std::to_string(status));

    std::string response;
    char buffer[8192];
    DWORD read = 0;
    do {
        if (!WinHttpReadData(request, buffer, sizeof(buffer), &read))
            throw std::runtime_error("Cannot read input response: " + std::to_string(GetLastError()));
        response.append(buffer, read);
    } while (read != 0);
    return response;
}
}

std::string getInputData(int day) {
    if (day < 1 || day > 25) throw std::invalid_argument("Day must be between 1 and 25");
    std::ostringstream name;
    name << std::setfill('0') << std::setw(2) << day << ".txt";
    const auto path = std::filesystem::path(AOC_PROJECT_DIR) / "data" / name.str();
    if (std::filesystem::exists(path)) {
        std::ifstream file(path, std::ios::binary);
        if (!file) throw std::runtime_error("Cannot read cached input: " + path.string());
        std::ostringstream contents;
        contents << file.rdbuf();
        if (file.bad()) throw std::runtime_error("Cannot read cached input: " + path.string());
        return contents.str();
    }

    const auto input = downloadInput(day);
    std::filesystem::create_directories(path.parent_path());
    std::ofstream file(path, std::ios::binary);
    if (!file || !(file << input)) throw std::runtime_error("Cannot write cached input: " + path.string());
    file.close();
    if (!file) throw std::runtime_error("Cannot write cached input: " + path.string());
    return input;
}