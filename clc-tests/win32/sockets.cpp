// D151: Winsock, against itself on 127.0.0.1 and against a host when given one.
#define _WINSOCK_DEPRECATED_NO_WARNINGS
#include <winsock2.h>
#include <ws2tcpip.h>
#include <stdio.h>
#include <string>
#include <thread>
#include <vector>
static void check(const char *what, bool ok) { printf("%s %s\n", what, ok ? "ok" : "FAILED"); if (!ok) printf("  error %d\n", WSAGetLastError()); }
static std::string all(SOCKET s) { std::string r; char b[4096]; int n; while ((n = recv(s, b, sizeof b, 0)) > 0) r.append(b, n); return r; }
int main(int argc, char **argv) {
    setvbuf(stdout, NULL, _IONBF, 0);
    WSADATA d; int started = WSAStartup(MAKEWORD(2, 2), &d); printf("startup %d version %x\n", started, d.wVersion);
    if (argc > 2) {
        addrinfo hint = {}, *list; hint.ai_socktype = SOCK_STREAM; int e = getaddrinfo(argv[1], argv[2], &hint, &list); if (e) { printf("getaddrinfo %d\n", e); return 1; }
        SOCKET s = socket(list->ai_family, list->ai_socktype, list->ai_protocol); check("connect host", connect(s, list->ai_addr, (int)list->ai_addrlen) == 0); freeaddrinfo(list);
        std::string q = "GET / HTTP/1.0\r\nHost: "; q += argv[1]; q += "\r\n\r\n"; send(s, q.data(), (int)q.size(), 0); std::string r = all(s); printf("%s\n", r.c_str()); closesocket(s); return r.empty();
    }
    SOCKET l = socket(AF_INET, SOCK_STREAM, 0); sockaddr_in a = {}; a.sin_family = AF_INET; a.sin_addr.s_addr = htonl(INADDR_LOOPBACK); int n = sizeof a;
    check("bind", bind(l, (sockaddr *)&a, sizeof a) == 0); check("listen", listen(l, 5) == 0); getsockname(l, (sockaddr *)&a, &n); check("port", a.sin_port != 0);
    std::thread server([&] { for (int i = 0; i < 3; i++) { sockaddr_in p; int m = sizeof p; SOCKET c = accept(l, (sockaddr *)&p, &m); std::string r = all(c); std::string back(r.rbegin(), r.rend());
        size_t at = 0; while (at < back.size()) { int k = send(c, back.data() + at, (int)(back.size() - at), 0); if (k <= 0) break; at += k; } closesocket(c); } });
    std::vector<std::thread> clients; std::string got[3];
    for (int i = 0; i < 3; i++) clients.emplace_back([&, i] { SOCKET c = socket(AF_INET, SOCK_STREAM, 0); if (connect(c, (sockaddr *)&a, sizeof a)) return; std::string q = i == 2 ? std::string(200000, 'z') : "hello " + std::to_string(i);
        std::thread w([&] { size_t at = 0; while (at < q.size()) { int k = send(c, q.data() + at, (int)(q.size() - at), 0); if (k <= 0) break; at += k; } shutdown(c, SD_SEND); }); w.join(); got[i] = all(c); closesocket(c); });
    for (auto &c : clients) c.join(); server.join(); printf("%s, %s, %zu\n", got[0].c_str(), got[1].c_str(), got[2].size());
    SOCKET c = socket(AF_INET, SOCK_STREAM, 0); u_long on = 1; ioctlsocket(c, FIONBIO, &on); int e = connect(c, (sockaddr *)&a, sizeof a); check("nonblocking connect", e == 0 || WSAGetLastError() == WSAEWOULDBLOCK);
    fd_set w; FD_ZERO(&w); FD_SET(c, &w); timeval t = {5, 0}; check("select writes", select(0, NULL, &w, NULL, &t) == 1 && FD_ISSET(c, &w));
    SOCKET s = accept(l, NULL, NULL); char b[100]; check("would block", recv(c, b, 100, 0) < 0 && WSAGetLastError() == WSAEWOULDBLOCK);
    WSAPOLLFD pf = {c, POLLRDNORM, 0}; check("poll times out", WSAPoll(&pf, 1, 30) == 0); send(s, "ping", 4, 0); check("poll reads", WSAPoll(&pf, 1, 5000) == 1 && (pf.revents & POLLRDNORM));
    check("peek", recv(c, b, 100, MSG_PEEK) == 4); u_long there = 0; ioctlsocket(c, FIONREAD, &there); check("fionread", there == 4); check("recv", recv(c, b, 100, 0) == 4);
    WSAEVENT ev = WSACreateEvent(); WSAEventSelect(c, ev, FD_READ | FD_CLOSE); std::thread late([&] { Sleep(50); send(s, "x", 1, 0); }); check("event", WSAWaitForMultipleEvents(1, &ev, FALSE, 5000, FALSE) == WSA_WAIT_EVENT_0);
    WSANETWORKEVENTS ne; WSAEnumNetworkEvents(c, ev, &ne); check("events", ne.lNetworkEvents & FD_READ); late.join(); recv(c, b, 100, 0); closesocket(s); Sleep(20); check("end", recv(c, b, 100, 0) == 0); closesocket(c); closesocket(l);
    c = socket(AF_INET, SOCK_STREAM, 0); check("refused", connect(c, (sockaddr *)&a, sizeof a) != 0 && WSAGetLastError() == WSAECONNREFUSED); closesocket(c);
    SOCKET u = socket(AF_INET, SOCK_DGRAM, 0), v = socket(AF_INET, SOCK_DGRAM, 0); a.sin_port = 0; bind(u, (sockaddr *)&a, sizeof a); n = sizeof a; getsockname(u, (sockaddr *)&a, &n);
    sendto(v, "datagram", 8, 0, (sockaddr *)&a, sizeof a); sockaddr_in from; n = sizeof from; int k = recvfrom(u, b, 100, 0, (sockaddr *)&from, &n); check("udp", k == 8 && !memcmp(b, "datagram", 8)); sendto(u, "back", 4, 0, (sockaddr *)&from, n); check("udp back", recv(v, b, 100, 0) == 4);
    DWORD limit = 50; setsockopt(u, SOL_SOCKET, SO_RCVTIMEO, (char *)&limit, 4); check("timeout", recv(u, b, 100, 0) < 0 && WSAGetLastError() == WSAETIMEDOUT); closesocket(u); closesocket(v);
    addrinfo *list; check("localhost", getaddrinfo("localhost", "80", NULL, &list) == 0); char text[64]; check("inet_ntop", inet_ntop(AF_INET, &a.sin_addr, text, 64) && !strcmp(text, "127.0.0.1")); check("inet_pton", inet_pton(AF_INET, "10.1.2.3", b) == 1 && b[3] == 3);
    printf("cleanup %d\n", WSACleanup()); return 23;
}
