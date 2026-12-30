# Stability

> [!WARNING]
> Zirco is archived and no longer maintained as of 2026-12-30. See [release notes](https://github.com/zirco-lang/zrc/releases/tag/v1.0.0) and [announcement](https://logandevine.com/posts/zirco-1-0-saying-goodbye/).

Zirco is a highly experimental language that is under active development. The language and its
semantics are not stable, and they may change without warning. This includes the language's
syntax, semantics, compiler API, and standard library. **Zirco is not intended for production use.**

This book is not a stable reference for the language. It is a best-effort attempt to document the
language as it evolves, but it may be out of date. The content of this book may change without
warning (along with the language itself), and it may not be a reliable reference for the language.

Please refer to the [Zirco GitHub organization][github] for the latest information about the
language and its development.

> [!CAUTION]
> **DO NOT USE THIS LANGUAGE IN PRODUCTION.** Code that compiles under one version may break,
> no longer compile, or **entirely change semantics** under a different version. Additionally, the
> compiler itself is not stable, and it may crash or produce incorrect code.
>
> If you want to use Zirco, we highly recommend pinning a specific commit of the compiler, and only
> updating after you have thoroughly tested your code against the new version. Even then, there is
> no guarantee that your code will continue to work.
>
> **Use at your own risk.** You have been warned.

[github]: https://github.com/zirco-lang/zrc
