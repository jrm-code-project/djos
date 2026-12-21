// tls.cpp -- Schannel through SSPI, and CRYPT32's chains (D152): tls.exe HOST PORT NAME [tls12]
// connects to an HTTPS server (openssl s_server -www) at HOST:PORT, makes the handshake for the server
// name NAME with Schannel checking the certificate, prints the protocol, the certificate's names and the
// chain's verdicts, sends a GET through EncryptMessage, reads the answer through DecryptMessage, and
// closes with a close_notify.  With "tls12" the credentials enable TLS 1.2 only.  The exit code counts the
// checks that passed.
#define WIN32_LEAN_AND_MEAN
#define SECURITY_WIN32
#include <winsock2.h>
#include <ws2tcpip.h>
#include <windows.h>
#include <security.h>
#include <schannel.h>
#include <wincrypt.h>
#include <stdio.h>
#include <string.h>
#include <string>
#include <vector>

#pragma comment(lib, "ws2_32.lib")
#pragma comment(lib, "secur32.lib")
#pragma comment(lib, "crypt32.lib")

static int passed = 0;
static void check(bool ok, const char *what) {
    printf("%s %s\n", what, ok ? "ok" : "FAILED");
    if (ok) passed++;
}

static SOCKET connect_to(const char *host, const char *port) {
    addrinfo hints = {}, *found = nullptr;
    hints.ai_family = AF_INET;
    hints.ai_socktype = SOCK_STREAM;
    if (getaddrinfo(host, port, &hints, &found) != 0) return INVALID_SOCKET;
    SOCKET s = socket(AF_INET, SOCK_STREAM, IPPROTO_TCP);
    if (connect(s, found->ai_addr, (int)found->ai_addrlen) != 0) { closesocket(s); s = INVALID_SOCKET; }
    freeaddrinfo(found);
    return s;
}

static bool send_all(SOCKET s, const void *data, DWORD size) {
    const char *p = (const char *)data;
    while (size > 0) {
        int n = send(s, p, (int)size, 0);
        if (n <= 0) return false;
        p += n; size -= n;
    }
    return true;
}

// The handshake: returns the status of the last InitializeSecurityContext; leftover bytes stay in EXTRA.
static SECURITY_STATUS handshake(SOCKET s, CredHandle *cred, CtxtHandle *ctx, const wchar_t *name, std::vector<char> &extra) {
    DWORD flags = ISC_REQ_SEQUENCE_DETECT | ISC_REQ_REPLAY_DETECT | ISC_REQ_CONFIDENTIALITY | ISC_REQ_ALLOCATE_MEMORY | ISC_REQ_STREAM;
    DWORD got = 0;
    SecBuffer out[1] = {{0, SECBUFFER_TOKEN, nullptr}};
    SecBufferDesc outd = {SECBUFFER_VERSION, 1, out};
    SECURITY_STATUS st = InitializeSecurityContextW(cred, nullptr, (SEC_WCHAR *)name, flags, 0, 0, nullptr, 0, ctx, &outd, &got, nullptr);
    if (st != SEC_I_CONTINUE_NEEDED) return st;
    send_all(s, out[0].pvBuffer, out[0].cbBuffer);
    FreeContextBuffer(out[0].pvBuffer);
    std::vector<char> data;
    char chunk[16384];
    bool need = true;
    for (;;) {
        if (need) {
            int n = recv(s, chunk, sizeof chunk, 0);
            if (n <= 0) return SEC_E_INTERNAL_ERROR;
            data.insert(data.end(), chunk, chunk + n);
        }
        SecBuffer in[2] = {{(unsigned long)data.size(), SECBUFFER_TOKEN, data.data()}, {0, SECBUFFER_EMPTY, nullptr}};
        SecBufferDesc ind = {SECBUFFER_VERSION, 2, in};
        out[0] = {0, SECBUFFER_TOKEN, nullptr};
        st = InitializeSecurityContextW(cred, ctx, (SEC_WCHAR *)name, flags, 0, 0, &ind, 0, nullptr, &outd, &got, nullptr);
        if (st == SEC_E_INCOMPLETE_MESSAGE) { need = true; continue; }
        if ((st == SEC_E_OK || st == SEC_I_CONTINUE_NEEDED) && out[0].cbBuffer > 0 && out[0].pvBuffer) {
            send_all(s, out[0].pvBuffer, out[0].cbBuffer);
            FreeContextBuffer(out[0].pvBuffer);
        }
        if (st != SEC_E_OK && st != SEC_I_CONTINUE_NEEDED) return st;
        if (in[1].BufferType == SECBUFFER_EXTRA && in[1].cbBuffer > 0) {
            std::vector<char> rest(data.end() - in[1].cbBuffer, data.end());
            data.swap(rest);
            need = false;
        } else {
            data.clear();
            need = true;
        }
        if (st == SEC_E_OK) { extra = data; return st; }
    }
}

static std::string ascii(const wchar_t *w) {
    std::string out;
    for (; *w; w++) out += (char)*w;
    return out;
}

int main(int argc, char **argv) {
    if (argc < 4) { printf("tls.exe HOST PORT NAME [tls12]\n"); return 1; }
    bool tls12 = argc > 4 && strcmp(argv[4], "tls12") == 0;
    setvbuf(stdout, nullptr, _IONBF, 0);
    WSADATA wsa;
    WSAStartup(MAKEWORD(2, 2), &wsa);
    wchar_t name[256];
    MultiByteToWideChar(CP_ACP, 0, argv[3], -1, name, 256);

    PSecurityFunctionTableW table = InitSecurityInterfaceW();
    check(table && table->EncryptMessage && table->DecryptMessage, "interface");

    SCHANNEL_CRED sc = {};
    sc.dwVersion = SCHANNEL_CRED_VERSION;
    sc.grbitEnabledProtocols = tls12 ? SP_PROT_TLS1_2_CLIENT : 0;
    sc.dwFlags = SCH_CRED_NO_DEFAULT_CREDS;
    CredHandle cred;
    TimeStamp expiry;
    SECURITY_STATUS st = AcquireCredentialsHandleW(nullptr, (SEC_WCHAR *)UNISP_NAME_W, SECPKG_CRED_OUTBOUND, nullptr, &sc, nullptr, nullptr, &cred, &expiry);
    check(st == SEC_E_OK, "credentials");

    // a name the certificate does not have: Schannel refuses it
    {
        SOCKET s = connect_to(argv[1], argv[2]);
        CtxtHandle ctx;
        std::vector<char> extra;
        st = handshake(s, &cred, &ctx, L"wrong.example", extra);
        printf("wrong name: %08lX\n", (unsigned long)st);
        check(st == SEC_E_WRONG_PRINCIPAL, "wrong name refused");
        DeleteSecurityContext(&ctx);
        closesocket(s);
    }

    SOCKET s = connect_to(argv[1], argv[2]);
    check(s != INVALID_SOCKET, "connect");
    CtxtHandle ctx;
    std::vector<char> data;
    st = handshake(s, &cred, &ctx, name, data);
    check(st == SEC_E_OK, "handshake");
    if (st != SEC_E_OK) { printf("status %08lX\n", (unsigned long)st); return passed; }

    SecPkgContext_ConnectionInfo info;
    QueryContextAttributesW(&ctx, SECPKG_ATTR_CONNECTION_INFO, &info);
    printf("protocol %s\n", info.dwProtocol == SP_PROT_TLS1_3_CLIENT ? "TLS 1.3" : info.dwProtocol == SP_PROT_TLS1_2_CLIENT ? "TLS 1.2" : "other");
    check(tls12 ? info.dwProtocol == SP_PROT_TLS1_2_CLIENT : info.dwProtocol == SP_PROT_TLS1_3_CLIENT, "protocol");

    SecPkgContext_StreamSizes sizes;
    st = QueryContextAttributesW(&ctx, SECPKG_ATTR_STREAM_SIZES, &sizes);
    check(st == SEC_E_OK && sizes.cbMaximumMessage >= 16384 && sizes.cbHeader > 0 && sizes.cbTrailer > 0, "stream sizes");

    // the server's certificate, and CRYPT32's view of it
    PCCERT_CONTEXT cert = nullptr;
    st = QueryContextAttributesW(&ctx, SECPKG_ATTR_REMOTE_CERT_CONTEXT, &cert);
    check(st == SEC_E_OK && cert, "certificate");
    if (cert) {
        wchar_t text[256];
        CertGetNameStringW(cert, CERT_NAME_SIMPLE_DISPLAY_TYPE, 0, nullptr, text, 256);
        printf("subject %s\n", ascii(text).c_str());
        CertGetNameStringW(cert, CERT_NAME_SIMPLE_DISPLAY_TYPE, CERT_NAME_ISSUER_FLAG, nullptr, text, 256);
        printf("issuer %s\n", ascii(text).c_str());
        CertGetNameStringW(cert, CERT_NAME_DNS_TYPE, 0, nullptr, text, 256);
        printf("dns %s\n", ascii(text).c_str());
        PCERT_EXTENSION san = CertFindExtension(szOID_SUBJECT_ALT_NAME2, cert->pCertInfo->cExtension, cert->pCertInfo->rgExtension);
        check(san != nullptr && san->Value.cbData > 0, "subject alternative name");

        CERT_CHAIN_PARA para = {sizeof para};
        PCCERT_CHAIN_CONTEXT chain = nullptr;
        BOOL ok = CertGetCertificateChain(nullptr, cert, nullptr, cert->hCertStore, &para, 0, nullptr, &chain);
        check(ok && chain && chain->TrustStatus.dwErrorStatus == 0, "chain trusted");
        if (ok && chain) {
            printf("chain %lu elements\n", chain->rgpChain[0]->cElement);
            for (DWORD k = 0; k < chain->rgpChain[0]->cElement; k++) {
                PCCERT_CONTEXT c = chain->rgpChain[0]->rgpElement[k]->pCertContext;
                CertGetNameStringW(c, CERT_NAME_SIMPLE_DISPLAY_TYPE, 0, nullptr, text, 256);
                printf("  %s\n", ascii(text).c_str());
            }
            const wchar_t *names[2] = {name, L"other.example"};
            for (int k = 0; k < 2; k++) {
                SSL_EXTRA_CERT_CHAIN_POLICY_PARA ssl = {};
                ssl.cbSize = sizeof ssl;
                ssl.dwAuthType = AUTHTYPE_SERVER;
                ssl.pwszServerName = (wchar_t *)names[k];
                CERT_CHAIN_POLICY_PARA policy = {sizeof policy, 0, &ssl};
                CERT_CHAIN_POLICY_STATUS status = {sizeof status};
                CertVerifyCertificateChainPolicy(CERT_CHAIN_POLICY_SSL, chain, &policy, &status);
                printf("policy %s: %08lX\n", ascii(names[k]).c_str(), status.dwError);
                check(k == 0 ? status.dwError == 0 : status.dwError == (DWORD)CERT_E_CN_NO_MATCH, "policy");
            }
            CertFreeCertificateChain(chain);
        }
        CertFreeCertificateContext(cert);
    }

    // a request, sealed
    const char *request = "GET / HTTP/1.0\r\n\r\n";
    std::vector<char> message(sizes.cbHeader + strlen(request) + sizes.cbTrailer);
    memcpy(message.data() + sizes.cbHeader, request, strlen(request));
    SecBuffer seal[4] = {{sizes.cbHeader, SECBUFFER_STREAM_HEADER, message.data()},
                         {(unsigned long)strlen(request), SECBUFFER_DATA, message.data() + sizes.cbHeader},
                         {sizes.cbTrailer, SECBUFFER_STREAM_TRAILER, message.data() + sizes.cbHeader + strlen(request)},
                         {0, SECBUFFER_EMPTY, nullptr}};
    SecBufferDesc seald = {SECBUFFER_VERSION, 4, seal};
    st = EncryptMessage(&ctx, 0, &seald, 0);
    check(st == SEC_E_OK, "encrypt");
    send_all(s, message.data(), seal[0].cbBuffer + seal[1].cbBuffer + seal[2].cbBuffer);

    // the answer, opened record by record
    std::string answer;
    char chunk[16384];
    bool closed = false;
    for (int rounds = 0; rounds < 1000 && !closed;) {
        if (data.empty()) {
            int n = recv(s, chunk, sizeof chunk, 0);
            if (n <= 0) break;
            data.insert(data.end(), chunk, chunk + n);
        }
        SecBuffer open[4] = {{(unsigned long)data.size(), SECBUFFER_DATA, data.data()}, {0, SECBUFFER_EMPTY, nullptr},
                             {0, SECBUFFER_EMPTY, nullptr}, {0, SECBUFFER_EMPTY, nullptr}};
        SecBufferDesc opend = {SECBUFFER_VERSION, 4, open};
        st = DecryptMessage(&ctx, &opend, 0, nullptr);
        if (st == SEC_E_INCOMPLETE_MESSAGE) {
            int n = recv(s, chunk, sizeof chunk, 0);
            if (n <= 0) break;
            data.insert(data.end(), chunk, chunk + n);
            continue;
        }
        rounds++;
        if (st == SEC_I_CONTEXT_EXPIRED) { closed = true; break; }
        if (st != SEC_E_OK && st != SEC_I_RENEGOTIATE) { printf("decrypt %08lX\n", (unsigned long)st); break; }
        std::vector<char> rest;
        for (int k = 1; k < 4; k++) {
            if (open[k].BufferType == SECBUFFER_DATA) answer.append((char *)open[k].pvBuffer, open[k].cbBuffer);
            if (open[k].BufferType == SECBUFFER_EXTRA) rest.assign((char *)open[k].pvBuffer, (char *)open[k].pvBuffer + open[k].cbBuffer);
        }
        data.swap(rest);
    }
    printf("answer %s\n", answer.substr(0, answer.find("\r\n")).c_str());
    check(answer.rfind("HTTP/1.0 200 ok", 0) == 0, "answer");
    check(answer.find("</HTML>") != std::string::npos || answer.find("</html>") != std::string::npos, "whole answer");

    // close_notify
    DWORD shutdown_token = SCHANNEL_SHUTDOWN;
    SecBuffer control[1] = {{sizeof shutdown_token, SECBUFFER_TOKEN, &shutdown_token}};
    SecBufferDesc controld = {SECBUFFER_VERSION, 1, control};
    check(ApplyControlToken(&ctx, &controld) == SEC_E_OK, "shutdown");
    SecBuffer out[1] = {{0, SECBUFFER_TOKEN, nullptr}};
    SecBufferDesc outd = {SECBUFFER_VERSION, 1, out};
    DWORD got = 0;
    st = InitializeSecurityContextW(&cred, &ctx, nullptr, ISC_REQ_ALLOCATE_MEMORY | ISC_REQ_STREAM, 0, 0, nullptr, 0, nullptr, &outd, &got, nullptr);
    check(st == SEC_E_OK && out[0].cbBuffer > 0, "close_notify");
    if (out[0].pvBuffer) { send_all(s, out[0].pvBuffer, out[0].cbBuffer); FreeContextBuffer(out[0].pvBuffer); }
    closesocket(s);
    DeleteSecurityContext(&ctx);
    FreeCredentialsHandle(&cred);
    printf("passed %d\n", passed);
    return passed;
}
