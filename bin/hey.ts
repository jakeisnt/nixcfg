#!/usr/bin/env bun
import { homedir } from "node:os";
import { parseArgs } from "node:util";

const LINUX_CHECK_TARGETS = ["work", "xps"] as const;
// The first migration runs with upstream Nix, before Determinate configures its cache.
// https://docs.determinate.systems/guides/advanced-installation/
const DETERMINATE_BOOTSTRAP_OPTIONS = [
  "--option", "extra-substituters", "https://install.determinate.systems",
  "--option", "extra-trusted-public-keys",
  "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM=",
];

type Platform = "darwin" | "linux";
type Options = { yes: boolean };

class CommandError extends Error {
  constructor(command: string, readonly exitCode: number) {
    super(`${command} exited with status ${exitCode}`);
  }
}

export async function runCommand(command: string[]): Promise<void> {
  // Bun's shell pipes and buffers output. Direct descriptors preserve Nix's
  // terminal detection, progress redraws, colours, and interactive sudo input.
  const child = Bun.spawn(command, { stdio: ["inherit", "inherit", "inherit"] });
  const exitCode = await child.exited;
  if (exitCode !== 0) throw new CommandError(command[0], exitCode);
}

export function platform(): Platform {
  if (process.platform === "darwin") return "darwin";
  if (process.platform === "linux") return "linux";
  throw new Error(`Unsupported platform: ${process.platform}`);
}

export function flakePath(currentPlatform: Platform = platform()): string {
  if (currentPlatform === "darwin") {
    return process.env.DOTFILES || `${process.env.HOME || homedir()}/Documents/jakeisnt/nixcfg`;
  }
  return "/etc/nixos";
}

export function darwinTarget(): string {
  return process.env.DARWIN_TARGET || "mac";
}

function usage(): string {
  return `Usage: hey [--yes] <command> [arguments]

Commands:
  build                  Build the current system without switching
  check                  Evaluate the flake and build all native checks
  find <package>         Search nixpkgs for a package
  gc                     Delete generations older than 30 days and collect garbage
  rebuild                Build and switch to the current system
  upgrade                Update and commit flake inputs, then rebuild

Options:
  --yes                  Allow destructive commands in non-interactive use
  -h, --help             Show this help
`;
}

function requireConfirmation(command: string, options: Options): void {
  if (!process.stdin.isTTY && !options.yes) {
    throw new Error(`${command} requires an interactive terminal or --yes`);
  }
}

// Match nix.gc.options in default.nix, so `hey gc` does what the weekly timer does.
export const GC_RETENTION = "30d";

// nix-collect-garbage prunes only the caller's profiles, so collect twice:
// as the user (user and Home Manager profiles), then as root (system
// generations, which pin most of the store).  Each pass also collects paths.
export function gcCommands(): string[][] {
  const collect = ["nix-collect-garbage", "--delete-older-than", GC_RETENTION];
  return [collect, ["sudo", ...collect]];
}

async function gc(options: Options): Promise<void> {
  requireConfirmation("gc", options);
  for (const command of gcCommands()) await runCommand(command);
}

async function rebuild(options: Options): Promise<void> {
  requireConfirmation("rebuild", options);
  const flake = flakePath();
  if (platform() === "darwin") {
    await runCommand([
      "darwin-rebuild", "switch", "--flake", `${flake}#${darwinTarget()}`,
      "--option", "pure-eval", "no",
    ]);
  } else {
    await runCommand([
      "sudo", "nixos-rebuild", "switch", "--flake", flake,
      "--option", "pure-eval", "no", ...DETERMINATE_BOOTSTRAP_OPTIONS,
    ]);
  }
}

async function build(): Promise<void> {
  const flake = flakePath();
  if (platform() === "darwin") {
    await runCommand([
      "nix", "build", `${flake}#darwinConfigurations.${darwinTarget()}.system`,
      "--option", "pure-eval", "no",
    ]);
  } else {
    await runCommand([
      "sudo", "nixos-rebuild", "build", "--flake", flake,
      "--option", "pure-eval", "no", ...DETERMINATE_BOOTSTRAP_OPTIONS,
    ]);
  }
}

async function findPackage(packageName: string): Promise<void> {
  await runCommand(["nix", "search", "nixpkgs", packageName]);
}

async function check(): Promise<void> {
  const flake = flakePath();
  await runCommand(["nix", "flake", "check", flake, "--all-systems", "--no-build"]);

  if (platform() === "darwin") {
    await runCommand([
      "nix", "build", `${flake}#checks.aarch64-darwin.${darwinTarget()}`,
      "--option", "pure-eval", "no",
    ]);
    return;
  }

  for (const target of LINUX_CHECK_TARGETS) {
    await runCommand([
      "nix", "build", `${flake}#checks.x86_64-linux.${target}`,
      "--option", "pure-eval", "no", ...DETERMINATE_BOOTSTRAP_OPTIONS,
    ]);
  }
}

async function upgrade(options: Options): Promise<void> {
  requireConfirmation("upgrade", options);
  const flake = flakePath();
  await runCommand(["nix", "flake", "update", "--flake", flake, "--impure", "--commit-lock-file"]);
  await rebuild(options);
}

export async function main(args = Bun.argv.slice(2)): Promise<void> {
  const { values, positionals } = parseArgs({
    args,
    options: {
      yes: { type: "boolean", short: "y", default: false },
      help: { type: "boolean", short: "h", default: false },
    },
    allowPositionals: true,
    strict: true,
  });
  const options = { yes: values.yes ?? false };
  const [command, ...arguments_] = positionals;

  if (values.help || !command) {
    console.log(usage());
    return;
  }

  switch (command) {
    case "build":
      if (arguments_.length) throw new Error("Usage: hey build");
      await build();
      break;
    case "check":
      if (arguments_.length) throw new Error("Usage: hey check");
      await check();
      break;
    case "find":
      if (arguments_.length !== 1) throw new Error("Usage: hey find <package>");
      await findPackage(arguments_[0]);
      break;
    case "gc":
      if (arguments_.length) throw new Error("Usage: hey gc");
      await gc(options);
      break;
    case "rebuild":
      if (arguments_.length) throw new Error("Usage: hey rebuild");
      await rebuild(options);
      break;
    case "upgrade":
      if (arguments_.length) throw new Error("Usage: hey upgrade");
      await upgrade(options);
      break;
    default:
      throw new Error(`Unknown command: ${command}\n\n${usage()}`);
  }
}

if (import.meta.main && process.env.NODE_ENV !== "test") {
  main().catch((error: unknown) => {
    console.error(`hey: ${error instanceof Error ? error.message : error}`);
    process.exitCode = error instanceof CommandError ? error.exitCode : 1;
  });
}

if (process.env.NODE_ENV === "test") {
  const { expect, test } = await import("bun:test");
  const { $ } = await import("bun");
  const { mkdtempSync, chmodSync, rmSync } = await import("node:fs");
  const { tmpdir } = await import("node:os");
  test("resolves platform defaults", () => {
    expect(flakePath("linux")).toBe("/etc/nixos");
    expect(darwinTarget()).toBe(process.env.DARWIN_TARGET || "mac");
  });

  test("gc prunes user then system generations with the timer's retention", async () => {
    const collect = ["nix-collect-garbage", "--delete-older-than", GC_RETENTION];
    expect(gcCommands()).toEqual([collect, ["sudo", ...collect]]);
    const nixos = await Bun.file(`${import.meta.dir}/../default.nix`).text();
    expect(nixos).toContain(`options = "--delete-older-than ${GC_RETENTION}";`);
  });

  test("prints help without a command", async () => {
    const output: string[] = [];
    const originalLog = console.log;
    console.log = (message: string) => output.push(message);
    try {
      await main([]);
    } finally {
      console.log = originalLog;
    }
    expect(output.join("\n")).toContain("Usage: hey");
  });

  for (const mode of ["pipe", "terminal", "failure"] as const) {
    test.skipIf(mode === "terminal" && (process.platform !== "linux" || !Bun.which("script")))(
      `forwards commands through ${mode}`,
      async () => {
        const root = mkdtempSync(`${tmpdir()}/hey-test-`);
        const packageName = "package with spaces; $literal";
        const env = {
          ...process.env,
          NODE_ENV: "production",
          PATH: `${root}:${process.env.PATH}`,
          EXPECT_TTY: mode === "terminal" ? "true" : "false",
          CHILD_EXIT_CODE: mode === "failure" ? "42" : "0",
        };
        try {
          // A fake Nix executable exercises the real CLI without accessing Nix.
          await Bun.write(`${root}/nix`, `#!${process.execPath}
import { isatty } from "node:tty";
const terminals = [0, 1, 2].map(isatty);
if (terminals.some(value => String(value) !== process.env.EXPECT_TTY)) process.exit(90);
if (process.env.EXPECT_TTY === "true" &&
    (process.stdout.columns !== 40 || process.stderr.columns !== 40)) process.exit(92);
if (JSON.stringify(Bun.argv.slice(2)) !== ${JSON.stringify(JSON.stringify(["search", "nixpkgs", packageName]))}) process.exit(91);
process.stdout.write("\\x1b[32mprogress\\rfinished\\x1b[0m\\n");
process.stderr.write("child diagnostic\\n");
process.exit(Number(process.env.CHILD_EXIT_CODE));
`);
          chmodSync(`${root}/nix`, 0o755);
          const quote = (value: string) => `'${value.replaceAll("'", "'\\''")}'`;
          const command = [process.execPath, import.meta.path, "find", packageName];
          const result = mode === "terminal"
            ? await $`script -q -e -c ${`stty cols 40; ${command.map(quote).join(" ")}`} /dev/null`.env(env).quiet().nothrow()
            : await $`${command}`.env(env).quiet().nothrow();
          expect(result.exitCode).toBe(mode === "failure" ? 42 : 0);
          expect(result.stdout.toString()).toContain("\x1b[32mprogress\rfinished\x1b[0m");
          if (mode === "terminal") {
            // ONLCR must survive: LF alone produces staircase indentation.
            expect(result.stdout.toString()).toContain("child diagnostic\r\n");
          } else {
            expect(result.stderr.toString()).toContain("child diagnostic\n");
            expect(result.stdout.toString()).toBe("\x1b[32mprogress\rfinished\x1b[0m\n");
            if (mode === "failure") {
              expect(result.stderr.toString()).toBe("child diagnostic\nhey: nix exited with status 42\n");
            }
          }
        } finally {
          rmSync(root, { recursive: true, force: true });
        }
      },
    );
  }
}
