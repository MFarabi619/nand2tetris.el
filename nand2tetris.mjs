// Entry point of the simulator bundle that `nand2tetris-install' builds from
// the web-ide monorepo.
//
//   grade DIRECTORY         test every chip in DIRECTORY against the course's
//                           test scripts, reporting in GNU error format
//   check DIRECTORY [NAME]  compile the HDL on stdin, reporting as JSON; NAME
//                           is the name the chip must have
//   chips                   every built-in chip of the course's projects as
//                           JSON, in project order
//
// Parts that are not built-in chips are read from DIRECTORY.

import { readdirSync, readFileSync } from "node:fs";
import { basename, join } from "node:path";
import { FileSystem } from "@davidsouther/jiffies/fs.ts";
import { NodeFileSystemAdapter } from "@davidsouther/jiffies/fs_node.ts";
import { Err, isErr, Ok } from "@davidsouther/jiffies/result.ts";
import { Assignments, ChipProjects } from "@nand2tetris/projects/full.js";
import { build } from "@nand2tetris/simulator/chip/builder.js";
import { compare } from "@nand2tetris/simulator/compare.js";
import { CMP } from "@nand2tetris/simulator/languages/cmp.js";
import { HDL } from "@nand2tetris/simulator/languages/hdl.js";
import { TST } from "@nand2tetris/simulator/languages/tst.js";
import { ChipTest } from "@nand2tetris/simulator/test/chiptst.js";

const HDL_EXTENSION = ".hdl";
const fileSystem = new FileSystem(new NodeFileSystemAdapter());

function toDiagnostic({ message, span }, hdl) {
  const start = span?.start ?? 0;
  return {
    // The simulator prefixes its messages with the line it also reports in the span.
    message: message.replace(/^Line \d+: /, ""),
    start,
    end: span?.end ?? start,
    line: span?.line ?? 1,
    column: start - hdl.lastIndexOf("\n", start - 1),
  };
}

async function compile(hdl, directory, expectedName) {
  const parsed = HDL.parse(hdl);
  if (isErr(parsed)) return { diagnostic: toDiagnostic(Err(parsed), hdl) };
  const chip = await build({ parts: Ok(parsed), fs: fileSystem, dir: directory, name: expectedName });
  if (isErr(chip)) return { diagnostic: toDiagnostic(Err(chip), hdl) };
  return { chip: Ok(chip), chipLine: Ok(parsed).name.span?.line ?? 1 };
}

async function runTestScript(name, chip) {
  const test = Ok(ChipTest.from(Ok(TST.parse(Assignments[`${name}.tst`]))));
  await test.with(chip).setFileSystem(fileSystem).run();
  const expectedRows = Assignments[`${name}.cmp`].trimEnd().split("\n");
  const actualRows = test.log().trimEnd().split("\n");
  const cellDifferences = compare(Ok(CMP.parse(expectedRows.join("\n"))), Ok(CMP.parse(actualRows.join("\n"))));
  return { expectedRows, actualRows, differingRowIndices: [...new Set(cellDifferences.map(({ row }) => row))] };
}

async function gradeChip(directory, name) {
  const file = `${name}${HDL_EXTENSION}`;
  const { chip, chipLine, diagnostic } = await compile(readFileSync(join(directory, file), "utf8"), directory, name);
  if (diagnostic) {
    console.log(`${file}:${diagnostic.line}:${diagnostic.column}: error: ${diagnostic.message}`);
    return "failed";
  }
  if (!Object.hasOwn(Assignments, `${name}.tst`)) return "untested";
  try {
    const { expectedRows, actualRows, differingRowIndices } = await runTestScript(name, chip);
    if (differingRowIndices.length === 0) {
      console.log(`${file}:${chipLine}: info: passed`);
      return "passed";
    }
    console.log(
      `${file}:${chipLine}: error: ${differingRowIndices.length} of ${expectedRows.length - 1} rows differ from ${name}.cmp`,
    );
    console.log(`           ${expectedRows[0]}`);
    for (const rowIndex of differingRowIndices) {
      console.log(`  expected ${expectedRows[rowIndex] ?? ""}\n  actual   ${actualRows[rowIndex] ?? ""}`);
    }
  } catch (error) {
    console.log(`${file}:${chipLine}: error: ${error.message}`);
  }
  return "failed";
}

async function grade(directory) {
  const names = readdirSync(directory)
    .filter((file) => file.endsWith(HDL_EXTENSION))
    .map((file) => basename(file, HDL_EXTENSION))
    .sort();
  const namesByOutcome = { passed: [], failed: [], untested: [] };
  for (const name of names) {
    namesByOutcome[await gradeChip(directory, name)].push(name);
  }
  const { passed, failed } = namesByOutcome;
  const failedNames = failed.length ? `; failed: ${failed.join(", ")}` : "";
  console.log(`${passed.length}/${passed.length + failed.length} passed${failedNames}`);
  return failed.length ? 1 : 0;
}

async function check(directory, expectedName) {
  const { diagnostic } = await compile(readFileSync(process.stdin.fd, "utf8"), directory, expectedName);
  console.log(JSON.stringify(diagnostic ? [diagnostic] : []));
}

function extractDescription(hdl) {
  const [, comment = ""] = hdl.match(/\/\*\*([\s\S]*?)\*\//) ?? [];
  return comment
    .split("\n")
    .map((line) => line.replace(/^\s*\* ?/, "").trimEnd())
    .join("\n")
    .trim();
}

function chips() {
  const chipsByName = new Map();
  for (const project of Object.values(ChipProjects)) {
    const hdls = [
      ...Object.values(project.BUILTIN_CHIPS),
      ...Object.entries(project.CHIPS).flatMap(([file, hdl]) => (file.endsWith(HDL_EXTENSION) ? [hdl] : [])),
    ];
    for (const hdl of hdls) {
      const { name, ins, outs } = Ok(HDL.parse(hdl));
      // RAM16K is in project 3's CHIPS and in project 5's BUILTIN_CHIPS.
      if (!chipsByName.has(name.value)) {
        chipsByName.set(name.value, {
          name: name.value,
          description: extractDescription(hdl),
          inputs: ins,
          outputs: outs,
        });
      }
    }
  }
  console.log(JSON.stringify([...chipsByName.values()]));
}

const commands = { grade, check, chips };
const [command, ...commandArguments] = process.argv.slice(2);
if (!Object.hasOwn(commands, command)) {
  console.error("usage: node BUNDLE grade DIRECTORY | check DIRECTORY [NAME] | chips");
  process.exit(2);
}
process.exitCode = (await commands[command](...commandArguments)) ?? 0;
