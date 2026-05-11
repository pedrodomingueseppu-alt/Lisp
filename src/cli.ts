#!/usr/bin/env node
import { promises as fs } from 'fs';
import * as path from 'path';
import { imageToDxf, type ImageToDxfOptions } from './imageToDxf';

interface ParsedArgs {
  input?: string;
  output?: string;
  options: ImageToDxfOptions;
  help: boolean;
}

const NUMERIC_OPTIONS = new Set([
  'threshold',
  'turdSize',
  'alphaMax',
  'optTolerance',
  'scale',
  'curveSteps',
]);
const BOOLEAN_OPTIONS = new Set(['flipY', 'optCurve', 'blackOnWhite']);
const STRING_OPTIONS = new Set(['layer', 'turnPolicy']);

function printHelp(): void {
  process.stdout.write(
    [
      'Uso: image-to-dxf <entrada> <saida.dxf> [opções]',
      '',
      'Converte uma imagem raster (PNG/JPG/BMP/GIF) em DXF vetorial via Potrace.',
      '',
      'Opções de tracing (Potrace):',
      '  --threshold <0-255>      Limiar de binarização (padrão 128)',
      '  --turdSize <n>           Suprime manchas menores que n pixels (padrão 2)',
      '  --alphaMax <n>           Suavidade dos cantos (padrão 1)',
      '  --optTolerance <n>       Tolerância da otimização de curvas (padrão 0.2)',
      '  --optCurve <bool>        Otimiza curvas (padrão true)',
      '  --blackOnWhite <bool>    Traça pixels escuros sobre fundo claro (padrão true)',
      '  --turnPolicy <p>         black|white|left|right|minority|majority',
      '',
      'Opções de saída:',
      '  --scale <n>              Multiplicador aplicado a todas as coordenadas (padrão 1)',
      '  --flipY <bool>           Inverte Y para coordenadas CAD (padrão true)',
      '  --curveSteps <n>         Segmentos por curva Bézier (padrão 16)',
      '  --layer <nome>           Layer DXF de destino (padrão "0")',
      '',
      '  -h, --help               Exibe esta mensagem',
      '',
      'Exemplos:',
      '  image-to-dxf logo.png logo.dxf',
      '  image-to-dxf foto.jpg saida.dxf --threshold 160 --scale 0.1',
      '',
    ].join('\n'),
  );
}

function parseArgs(argv: string[]): ParsedArgs {
  const result: ParsedArgs = { options: {}, help: false };
  const positional: string[] = [];

  for (let i = 0; i < argv.length; i++) {
    const arg = argv[i];
    if (arg === '-h' || arg === '--help') {
      result.help = true;
      continue;
    }
    if (arg.startsWith('--')) {
      const key = arg.slice(2);
      const value = argv[i + 1];
      if (value === undefined) throw new Error(`Opção --${key} requer um valor`);
      i++;

      if (NUMERIC_OPTIONS.has(key)) {
        const n = Number(value);
        if (!Number.isFinite(n)) throw new Error(`--${key} espera número, recebeu '${value}'`);
        (result.options as Record<string, unknown>)[key] = n;
      } else if (BOOLEAN_OPTIONS.has(key)) {
        (result.options as Record<string, unknown>)[key] = parseBool(value);
      } else if (STRING_OPTIONS.has(key)) {
        (result.options as Record<string, unknown>)[key] = value;
      } else {
        throw new Error(`Opção desconhecida: --${key}`);
      }
    } else {
      positional.push(arg);
    }
  }

  result.input = positional[0];
  result.output = positional[1];
  return result;
}

function parseBool(value: string): boolean {
  const normalized = value.toLowerCase();
  if (['true', '1', 'yes', 'sim'].includes(normalized)) return true;
  if (['false', '0', 'no', 'nao', 'não'].includes(normalized)) return false;
  throw new Error(`Valor booleano inválido: '${value}'`);
}

async function main(): Promise<void> {
  const args = parseArgs(process.argv.slice(2));

  if (args.help || !args.input || !args.output) {
    printHelp();
    process.exit(args.help ? 0 : 1);
  }

  const inputPath = path.resolve(args.input);
  const outputPath = path.resolve(args.output);

  const dxf = await imageToDxf(inputPath, args.options);
  await fs.writeFile(outputPath, dxf, 'utf8');
  process.stdout.write(`DXF gerado: ${outputPath}\n`);
}

main().catch((err: unknown) => {
  const message = err instanceof Error ? err.message : String(err);
  process.stderr.write(`Erro: ${message}\n`);
  process.exit(1);
});
