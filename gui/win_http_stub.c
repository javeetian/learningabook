/* Minimal HTTP POST client backed by WinHTTP (Windows).
   Used by online translation services (Google / DeepL / OpenAI-compatible).
   Returns (status_code, body). status_code = 0 means transport/network error
   and body contains a message. */

#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/threads.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <winhttp.h>

static wchar_t *http_utf8_to_wide(const char *s) {
  int units = MultiByteToWideChar(CP_UTF8, 0, s, -1, NULL, 0);
  if (units <= 0) return NULL;
  wchar_t *out = (wchar_t *)malloc((size_t)units * sizeof(wchar_t));
  if (!out) return NULL;
  if (MultiByteToWideChar(CP_UTF8, 0, s, -1, out, units) <= 0) {
    free(out);
    return NULL;
  }
  return out;
}

static void http_set_error(char **resp_out, size_t *resp_len_out,
                           const char *stage, DWORD code) {
  char buf[256];
  int n = snprintf(buf, sizeof(buf), "%s failed (WinHTTP error %lu)",
                   stage, (unsigned long)code);
  if (n < 0) n = 0;
  if ((size_t)n >= sizeof(buf)) n = (int)sizeof(buf) - 1;
  char *copy = (char *)malloc((size_t)n + 1);
  if (copy) {
    memcpy(copy, buf, (size_t)n);
    copy[n] = '\0';
  }
  *resp_out = copy;
  *resp_len_out = copy ? (size_t)n : 0;
}

/* Returns 1 if an HTTP response was received (status_out is nonzero),
   0 on transport error (status_out=0, error text in resp_out). */
static int http_request_impl(const wchar_t *method, const char *url_u8,
                             const char *ctype_u8,
                             const char *extra_headers_u8,
                             const char *body, int body_len, int timeout_ms,
                             int *status_out, char **resp_out,
                             size_t *resp_len_out) {
  *status_out = 0;
  *resp_out = NULL;
  *resp_len_out = 0;
  if (timeout_ms < 1000) timeout_ms = 1000;

  wchar_t *wurl = http_utf8_to_wide(url_u8);
  if (!wurl) {
    http_set_error(resp_out, resp_len_out, "URL encoding", 0);
    return 0;
  }

  wchar_t host[256];
  wchar_t path[2048];
  wchar_t scheme[16];
  URL_COMPONENTSW uc;
  ZeroMemory(&uc, sizeof(uc));
  uc.dwStructSize = sizeof(uc);
  uc.lpszHostName = host;
  uc.dwHostNameLength = (DWORD)(sizeof(host) / sizeof(host[0]));
  uc.lpszUrlPath = path;
  uc.dwUrlPathLength = (DWORD)(sizeof(path) / sizeof(path[0]));
  uc.lpszScheme = scheme;
  uc.dwSchemeLength = (DWORD)(sizeof(scheme) / sizeof(scheme[0]));
  if (!WinHttpCrackUrl(wurl, 0, 0, &uc)) {
    DWORD err = GetLastError();
    http_set_error(resp_out, resp_len_out, "URL parse", err);
    free(wurl);
    return 0;
  }
  free(wurl);

  HINTERNET hSession = NULL;
  HINTERNET hConnect = NULL;
  HINTERNET hRequest = NULL;
  wchar_t *headers_w = NULL;
  char *buffer = NULL;
  size_t used = 0;
  size_t cap = 0;
  int ok = 0;

  hSession = WinHttpOpen(L"Mozilla/5.0 (Windows NT 10.0; Win64; x64) LearningABook/1.1.2",
                         WINHTTP_ACCESS_TYPE_DEFAULT_PROXY,
                         WINHTTP_NO_PROXY_NAME, WINHTTP_NO_PROXY_BYPASS, 0);
  if (!hSession) {
    http_set_error(resp_out, resp_len_out, "WinHttpOpen", GetLastError());
    goto cleanup;
  }
  WinHttpSetTimeouts(hSession, timeout_ms, timeout_ms, timeout_ms, timeout_ms);
  /* Use the current user's Internet/IE proxy settings when configured
     (WinHTTP's DEFAULT_PROXY uses the separate netsh WinHTTP proxy instead). */
  {
    WINHTTP_CURRENT_USER_IE_PROXY_CONFIG ie;
    ZeroMemory(&ie, sizeof(ie));
    if (WinHttpGetIEProxyConfigForCurrentUser(&ie)) {
      if (ie.lpszProxy && ie.lpszProxy[0] != L'\0') {
        WINHTTP_PROXY_INFO pi;
        ZeroMemory(&pi, sizeof(pi));
        pi.dwAccessType = WINHTTP_ACCESS_TYPE_NAMED_PROXY;
        pi.lpszProxy = ie.lpszProxy;
        pi.lpszProxyBypass = ie.lpszProxyBypass;
        WinHttpSetOption(hSession, WINHTTP_OPTION_PROXY, &pi, sizeof(pi));
      }
      if (ie.lpszAutoConfigUrl) GlobalFree(ie.lpszAutoConfigUrl);
      if (ie.lpszProxy) GlobalFree(ie.lpszProxy);
      if (ie.lpszProxyBypass) GlobalFree(ie.lpszProxyBypass);
    }
  }

  INTERNET_PORT port = uc.nPort;
  if (port == 0)
    port = (uc.nScheme == INTERNET_SCHEME_HTTPS) ? INTERNET_DEFAULT_HTTPS_PORT
                                                 : INTERNET_DEFAULT_HTTP_PORT;
  hConnect = WinHttpConnect(hSession, host, port, 0);
  if (!hConnect) {
    http_set_error(resp_out, resp_len_out, "WinHttpConnect", GetLastError());
    goto cleanup;
  }

  DWORD flags = (uc.nScheme == INTERNET_SCHEME_HTTPS) ? WINHTTP_FLAG_SECURE : 0;
  hRequest = WinHttpOpenRequest(hConnect, method, path, NULL,
                                WINHTTP_NO_REFERER,
                                WINHTTP_DEFAULT_ACCEPT_TYPES, flags);
  if (!hRequest) {
    http_set_error(resp_out, resp_len_out, "WinHttpOpenRequest", GetLastError());
    goto cleanup;
  }

  /* Extra headers (e.g. Authorization) are passed as "Name: value" lines
     separated by CRLF; keep the buffer dynamically sized. */
  size_t extra_len = extra_headers_u8 ? strlen(extra_headers_u8) : 0;
  size_t ctype_len = ctype_u8 ? strlen(ctype_u8) : 0;
  size_t headers_cap = ctype_len + extra_len + 512;
  char *headers_a = (char *)malloc(headers_cap);
  if (!headers_a) {
    http_set_error(resp_out, resp_len_out, "Out of memory", 0);
    goto cleanup;
  }
  {
    size_t elen = extra_len;
    while (elen > 0 && (extra_headers_u8[elen - 1] == '\r' ||
                        extra_headers_u8[elen - 1] == '\n')) {
      elen--;
    }
    if (ctype_len > 0) {
      if (elen > 0) {
        snprintf(headers_a, headers_cap,
                 "Content-Type: %s\r\n"
                 "Accept: application/json, text/plain, */*\r\n"
                 "User-Agent: Mozilla/5.0 (Windows NT 10.0; Win64; x64) LearningABook/1.2\r\n"
                 "%.*s\r\n",
                 ctype_u8, (int)elen, extra_headers_u8);
      } else {
        snprintf(headers_a, headers_cap,
                 "Content-Type: %s\r\n"
                 "Accept: application/json, text/plain, */*\r\n"
                 "User-Agent: Mozilla/5.0 (Windows NT 10.0; Win64; x64) LearningABook/1.2\r\n",
                 ctype_u8);
      }
    } else {
      if (elen > 0) {
        snprintf(headers_a, headers_cap,
                 "Accept: application/json, text/plain, */*\r\n"
                 "User-Agent: Mozilla/5.0 (Windows NT 10.0; Win64; x64) LearningABook/1.2\r\n"
                 "%.*s\r\n",
                 (int)elen, extra_headers_u8);
      } else {
        snprintf(headers_a, headers_cap,
                 "Accept: application/json, text/plain, */*\r\n"
                 "User-Agent: Mozilla/5.0 (Windows NT 10.0; Win64; x64) LearningABook/1.2\r\n");
      }
    }
  }
  headers_w = http_utf8_to_wide(headers_a);
  free(headers_a);
  if (!headers_w) {
    http_set_error(resp_out, resp_len_out, "Header encoding", 0);
    goto cleanup;
  }

  {
    BOOL sent = body
        ? WinHttpSendRequest(hRequest, headers_w, (DWORD)-1L,
                             (LPVOID)body, (DWORD)body_len,
                             (DWORD)body_len, 0)
        : WinHttpSendRequest(hRequest, headers_w, (DWORD)-1L,
                             WINHTTP_NO_REQUEST_DATA, 0, 0, 0);
    if (!sent) {
      http_set_error(resp_out, resp_len_out, "WinHttpSendRequest", GetLastError());
      goto cleanup;
    }
  }
  if (!WinHttpReceiveResponse(hRequest, NULL)) {
    http_set_error(resp_out, resp_len_out, "WinHttpReceiveResponse", GetLastError());
    goto cleanup;
  }

  DWORD status = 0;
  DWORD status_size = sizeof(status);
  if (!WinHttpQueryHeaders(hRequest,
                           WINHTTP_QUERY_STATUS_CODE | WINHTTP_QUERY_FLAG_NUMBER,
                           WINHTTP_HEADER_NAME_BY_INDEX, &status, &status_size,
                           WINHTTP_NO_HEADER_INDEX)) {
    http_set_error(resp_out, resp_len_out, "WinHttpQueryHeaders", GetLastError());
    goto cleanup;
  }

  const size_t max_response = 16 * 1024 * 1024;
  for (;;) {
    DWORD avail = 0;
    if (!WinHttpQueryDataAvailable(hRequest, &avail)) {
      http_set_error(resp_out, resp_len_out, "WinHttpQueryDataAvailable", GetLastError());
      free(buffer);
      buffer = NULL;
      goto cleanup;
    }
    if (avail == 0) break;
    if (used + avail > max_response) {
      http_set_error(resp_out, resp_len_out, "Response too large", 0);
      free(buffer);
      buffer = NULL;
      goto cleanup;
    }
    size_t needed = used + (size_t)avail;
    if (needed > cap) {
      size_t new_cap = cap ? cap : 4096;
      while (new_cap < needed) new_cap *= 2;
      char *tmp = (char *)realloc(buffer, new_cap);
      if (!tmp) {
        http_set_error(resp_out, resp_len_out, "Out of memory", 0);
        free(buffer);
        buffer = NULL;
        goto cleanup;
      }
      buffer = tmp;
      cap = new_cap;
    }
    DWORD got = 0;
    if (!WinHttpReadData(hRequest, buffer + used, avail, &got)) {
      http_set_error(resp_out, resp_len_out, "WinHttpReadData", GetLastError());
      free(buffer);
      buffer = NULL;
      goto cleanup;
    }
    if (got == 0) break;
    used += got;
  }

  *status_out = (int)status;
  *resp_out = buffer;
  *resp_len_out = used;
  buffer = NULL;
  ok = 1;

cleanup:
  if (buffer) free(buffer);
  if (headers_w) free(headers_w);
  if (hRequest) WinHttpCloseHandle(hRequest);
  if (hConnect) WinHttpCloseHandle(hConnect);
  if (hSession) WinHttpCloseHandle(hSession);
  return ok;
}

static int http_post_impl(const char *url_u8, const char *ctype_u8,
                          const char *extra_headers_u8,
                          const char *body, int body_len, int timeout_ms,
                          int *status_out, char **resp_out,
                          size_t *resp_len_out) {
  return http_request_impl(L"POST", url_u8, ctype_u8, extra_headers_u8,
                           body, body_len, timeout_ms,
                           status_out, resp_out, resp_len_out);
}

static int http_get_impl(const char *url_u8, const char *extra_headers_u8,
                         int timeout_ms, int *status_out, char **resp_out,
                         size_t *resp_len_out) {
  return http_request_impl(L"GET", url_u8, NULL, extra_headers_u8,
                           NULL, 0, timeout_ms,
                           status_out, resp_out, resp_len_out);
}

CAMLprim value caml_http_post(value v_url, value v_ctype, value v_headers,
                              value v_body, value v_timeout) {
  CAMLparam5(v_url, v_ctype, v_headers, v_body, v_timeout);
  CAMLlocal3(v_pair, v_status, v_response);
  int status = 0;
  char *response = NULL;
  size_t response_len = 0;
  size_t url_len = strlen(String_val(v_url));
  size_t ctype_len = strlen(String_val(v_ctype));
  size_t headers_len = strlen(String_val(v_headers));
  size_t body_len = (size_t)caml_string_length(v_body);
  char *url_copy = (char *)malloc(url_len + 1);
  char *ctype_copy = (char *)malloc(ctype_len + 1);
  char *headers_copy = (char *)malloc(headers_len + 1);
  char *body_copy = (char *)malloc(body_len + 1);
  int ok = 0;
  if (url_copy && ctype_copy && headers_copy && body_copy) {
    memcpy(url_copy, String_val(v_url), url_len + 1);
    memcpy(ctype_copy, String_val(v_ctype), ctype_len + 1);
    memcpy(headers_copy, String_val(v_headers), headers_len + 1);
    memcpy(body_copy, String_val(v_body), body_len);
    body_copy[body_len] = '\0';
    /* Release the OCaml runtime lock while WinHTTP blocks in network I/O so
       the GUI thread stays responsive and can repaint/process events. */
    caml_release_runtime_system();
    ok = http_post_impl(url_copy, ctype_copy, headers_copy, body_copy,
                        (int)body_len, Int_val(v_timeout), &status, &response,
                        &response_len);
    caml_acquire_runtime_system();
  }
  free(url_copy);
  free(ctype_copy);
  free(headers_copy);
  free(body_copy);
  if (!ok) {
    status = 0;
    if (!response) {
      const char *fallback = "Network request failed";
      response = strdup(fallback);
      response_len = response ? strlen(fallback) : 0;
    }
  }
  if (response && response_len > 0) {
    v_response = caml_alloc_initialized_string(response_len, response);
  } else {
    v_response = caml_alloc_initialized_string(0, "");
  }
  free(response);
  v_status = Val_int(status);
  v_pair = caml_alloc_tuple(2);
  Store_field(v_pair, 0, v_status);
  Store_field(v_pair, 1, v_response);
  CAMLreturn(v_pair);
}
CAMLprim value caml_http_get(value v_url, value v_headers, value v_timeout) {
  CAMLparam3(v_url, v_headers, v_timeout);
  CAMLlocal3(v_pair, v_status, v_response);
  int status = 0;
  char *response = NULL;
  size_t response_len = 0;
  size_t url_len = strlen(String_val(v_url));
  size_t headers_len = strlen(String_val(v_headers));
  char *url_copy = (char *)malloc(url_len + 1);
  char *headers_copy = (char *)malloc(headers_len + 1);
  int ok = 0;
  if (url_copy && headers_copy) {
    memcpy(url_copy, String_val(v_url), url_len + 1);
    memcpy(headers_copy, String_val(v_headers), headers_len + 1);
    caml_release_runtime_system();
    ok = http_get_impl(url_copy, headers_copy, Int_val(v_timeout),
                       &status, &response, &response_len);
    caml_acquire_runtime_system();
  }
  free(url_copy);
  free(headers_copy);
  if (!ok) {
    status = 0;
    if (!response) {
      const char *fallback = "Network request failed";
      response = strdup(fallback);
      response_len = response ? strlen(fallback) : 0;
    }
  }
  if (response && response_len > 0) {
    v_response = caml_alloc_initialized_string(response_len, response);
  } else {
    v_response = caml_alloc_initialized_string(0, "");
  }
  free(response);
  v_status = Val_int(status);
  v_pair = caml_alloc_tuple(2);
  Store_field(v_pair, 0, v_status);
  Store_field(v_pair, 1, v_response);
  CAMLreturn(v_pair);
}

#else

CAMLprim value caml_http_post(value v_url, value v_ctype, value v_headers,
                              value v_body, value v_timeout) {
  CAMLparam5(v_url, v_ctype, v_headers, v_body, v_timeout);
  CAMLlocal2(v_pair, v_response);
  (void)v_url;
  (void)v_ctype;
  (void)v_headers;
  (void)v_body;
  (void)v_timeout;
  const char *msg = "HTTP is not supported on this platform";
  v_response = caml_alloc_initialized_string(strlen(msg), msg);
  v_pair = caml_alloc_tuple(2);
  Store_field(v_pair, 0, Val_int(0));
  Store_field(v_pair, 1, v_response);
  CAMLreturn(v_pair);
}

CAMLprim value caml_http_get(value v_url, value v_headers, value v_timeout) {
  CAMLparam3(v_url, v_headers, v_timeout);
  CAMLlocal2(v_pair, v_response);
  (void)v_url;
  (void)v_headers;
  (void)v_timeout;
  const char *msg = "HTTP is not supported on this platform";
  v_response = caml_alloc_initialized_string(strlen(msg), msg);
  v_pair = caml_alloc_tuple(2);
  Store_field(v_pair, 0, Val_int(0));
  Store_field(v_pair, 1, v_response);
  CAMLreturn(v_pair);
}

#endif
