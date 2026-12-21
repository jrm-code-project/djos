// network.exe client ADDRESS PORT: connect, blocking and not, and talk to a server that answers each line reversed.
// network.exe server PORT: answer one connection's lines in capitals, a thread for it, until it ends.
// Written for DJOS's test of Win32 programs (D151); prints what it did through C++ streams.
#include <winsock2.h>
#include <ws2tcpip.h>
#include <iostream>
#include <iomanip>
#include <sstream>
#include <string>
#include <thread>
#include <algorithm>

static std::string read_line(SOCKET s) {
    std::string line; char c;
    while (recv(s, &c, 1, 0) == 1 && c != '\n') line += c;
    return line;
}
static void say(SOCKET s, const std::string& text) { send(s, text.data(), (int)text.size(), 0); }

static int client(const char* host, const char* port) {
    addrinfo hints{}, *list; hints.ai_family = AF_INET; hints.ai_socktype = SOCK_STREAM;
    int code = getaddrinfo(host, port, &hints, &list);
    std::cout << "address " << code << std::endl;
    if (code) return 1;
    SOCKET s = socket(AF_INET, SOCK_STREAM, 0);
    std::cout << "connect " << connect(s, list->ai_addr, (int)list->ai_addrlen) << std::endl;
    say(s, "hello\n");
    std::cout << "answer " << read_line(s) << std::endl;
    std::string big(100000, 'x'); big += "y\n";
    std::thread sender([&] { say(s, big); });
    std::string back = read_line(s);
    sender.join();
    std::cout << "big " << back.size() << " " << back.substr(0, 3) << std::endl;
    shutdown(s, SD_SEND);
    char c; std::cout << "end " << recv(s, &c, 1, 0) << std::endl;
    closesocket(s);
    s = socket(AF_INET, SOCK_STREAM, 0);
    u_long on = 1; ioctlsocket(s, FIONBIO, &on);
    int result = connect(s, list->ai_addr, (int)list->ai_addrlen), error = WSAGetLastError();
    fd_set w; FD_ZERO(&w); FD_SET(s, &w); timeval limit{10, 0};
    std::cout << "nonblocking " << result << " " << error << " select " << select(0, nullptr, &w, nullptr, &limit) << std::endl;
    say(s, "again\n");
    WSAPOLLFD p{s, POLLRDNORM, 0};
    std::cout << "poll " << WSAPoll(&p, 1, 10000) << " " << read_line(s) << std::endl;
    closesocket(s);
    sockaddr_in none = *(sockaddr_in*)list->ai_addr; none.sin_port = htons(1);
    s = socket(AF_INET, SOCK_STREAM, 0);
    result = connect(s, (sockaddr*)&none, sizeof none);
    std::cout << "refused " << result << " " << (WSAGetLastError() != 0) << std::endl;
    closesocket(s); freeaddrinfo(list);
    return 0;
}

static int server(const char* port) {
    SOCKET l = socket(AF_INET, SOCK_STREAM, 0);
    sockaddr_in a{}; a.sin_family = AF_INET; a.sin_port = htons((u_short)atoi(port));
    std::cout << "bind " << bind(l, (sockaddr*)&a, sizeof a) << " listen " << listen(l, 4) << std::endl;
    sockaddr_in from; int size = sizeof from;
    SOCKET s = accept(l, (sockaddr*)&from, &size);
    std::cout << "accepted " << (s != INVALID_SOCKET) << std::endl;
    int lines = 0;
    std::thread([&] {
        for (std::string line; !(line = read_line(s)).empty(); lines++) {
            std::transform(line.begin(), line.end(), line.begin(), [](unsigned char c) { return (char)toupper(c); });
            say(s, line + "\n");
        }
    }).join();
    closesocket(s); closesocket(l);
    std::cout << "served " << lines << std::endl;
    return lines;
}

int main(int argc, char** argv) {
    WSADATA d; WSAStartup(MAKEWORD(2, 2), &d);
    std::ostringstream text; text << std::fixed << std::setprecision(3) << 3.14159 << " " << std::hex << 255 << " " << std::setw(5) << "w";
    std::istringstream in("12 0.5 word"); int n; double x; std::string word; in >> n >> x >> word;
    std::cout << "streams " << text.str() << " " << n + x << " " << word << std::endl;
    int code = argc == 4 ? client(argv[2], argv[3]) : argc == 3 ? server(argv[2]) : 9;
    WSACleanup();
    return code;
}
