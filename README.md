# Tuna

An extensible computing environment written in Chez Scheme.

## Install

```sh
curl -fsSL https://raw.githubusercontent.com/jaybonthius/tuna/main/install.sh | sh
```

## Requirements

Linux, glibc 2.34, threaded Chez Scheme 10.4.1 or later, git 2.13, a C compiler, make, libtinfo development files.

macOS, Xcode command-line tools, threaded Chez Scheme 10.4.1 or later, git 2.13, make.

Optional; a plugin also needs what its imports need; the install loads all but test-browser and system-processes:

| Plugin | Needs |
|---|---|
| ansi-colors, terminal | Zig 0.16.x (macOS 13) |
| difftastic | difft 0.68 |
| downloads | curl, sha256sum, tar |
| git | git 2.38 |
| grep | rg |
| pi | Pi 1.5.0 |
| processes | Linux 5.4, or macOS 11 |
| system-processes | Linux 5.4 |
| search | libpcre2-8 built with JIT (macOS: Homebrew's pcre2) |
| test-browser | Chromium, Linux |
| voice | CMake 3.18, a C++17 compiler |
| web | CMake 3.13, a C++ compiler, pkg-config, OpenSSL, zlib, brotli and zstd development files (macOS: Homebrew's cmake, pkg-config, openssl@3, brotli, zstd); Chrome 123, Firefox 121 or Safari 17.5 |
| language plugins | the language server each README names |
