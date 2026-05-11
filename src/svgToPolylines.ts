import type { Point, Polyline } from './dxfWriter';

export interface FlattenOptions {
  curveSteps?: number;
}

const NUMBER_RE = /-?\d*\.?\d+(?:[eE][+-]?\d+)?/g;
const TOKEN_RE = /[a-zA-Z]|-?\d*\.?\d+(?:[eE][+-]?\d+)?/g;

export function parseSvgPaths(svg: string, options: FlattenOptions = {}): Polyline[] {
  const polylines: Polyline[] = [];
  const pathRegex = /<path\b[^>]*\bd="([^"]+)"/g;
  let match: RegExpExecArray | null;
  while ((match = pathRegex.exec(svg)) !== null) {
    polylines.push(...parsePathData(match[1], options));
  }
  return polylines;
}

export function parsePathData(d: string, options: FlattenOptions = {}): Polyline[] {
  const steps = Math.max(2, options.curveSteps ?? 16);
  const tokens = d.match(TOKEN_RE) ?? [];

  const polylines: Polyline[] = [];
  let current: Point = { x: 0, y: 0 };
  let subpathStart: Point = { x: 0, y: 0 };
  let buffer: Point[] = [];
  let lastControl: Point | null = null;
  let lastCommand = '';

  let i = 0;
  const peek = (): string | undefined => tokens[i];
  const num = (): number => {
    const t = tokens[i++];
    const v = parseFloat(t);
    if (!Number.isFinite(v)) throw new Error(`Token numérico inválido em path: ${t}`);
    return v;
  };
  const isCommand = (t: string | undefined): boolean => t !== undefined && /^[a-zA-Z]$/.test(t);

  const flushSubpath = (closed: boolean): void => {
    if (buffer.length >= 2) polylines.push({ points: buffer, closed });
    buffer = [];
  };

  while (i < tokens.length) {
    let cmd = peek();
    if (cmd === undefined) break;

    if (isCommand(cmd)) {
      i++;
    } else {
      if (!lastCommand) throw new Error('Path começa sem comando');
      cmd = lastCommand === 'M' ? 'L' : lastCommand === 'm' ? 'l' : lastCommand;
    }
    lastCommand = cmd;

    switch (cmd) {
      case 'M': {
        flushSubpath(false);
        current = { x: num(), y: num() };
        subpathStart = { ...current };
        buffer.push({ ...current });
        lastControl = null;
        break;
      }
      case 'm': {
        flushSubpath(false);
        current = { x: current.x + num(), y: current.y + num() };
        subpathStart = { ...current };
        buffer.push({ ...current });
        lastControl = null;
        break;
      }
      case 'L': {
        current = { x: num(), y: num() };
        buffer.push({ ...current });
        lastControl = null;
        break;
      }
      case 'l': {
        current = { x: current.x + num(), y: current.y + num() };
        buffer.push({ ...current });
        lastControl = null;
        break;
      }
      case 'H': {
        current = { x: num(), y: current.y };
        buffer.push({ ...current });
        lastControl = null;
        break;
      }
      case 'h': {
        current = { x: current.x + num(), y: current.y };
        buffer.push({ ...current });
        lastControl = null;
        break;
      }
      case 'V': {
        current = { x: current.x, y: num() };
        buffer.push({ ...current });
        lastControl = null;
        break;
      }
      case 'v': {
        current = { x: current.x, y: current.y + num() };
        buffer.push({ ...current });
        lastControl = null;
        break;
      }
      case 'C':
      case 'c': {
        const rel = cmd === 'c';
        const c1: Point = { x: num(), y: num() };
        const c2: Point = { x: num(), y: num() };
        const end: Point = { x: num(), y: num() };
        if (rel) {
          c1.x += current.x; c1.y += current.y;
          c2.x += current.x; c2.y += current.y;
          end.x += current.x; end.y += current.y;
        }
        flattenCubic(current, c1, c2, end, buffer, steps);
        current = end;
        lastControl = c2;
        break;
      }
      case 'S':
      case 's': {
        const rel = cmd === 's';
        const c1: Point = lastControl
          ? { x: 2 * current.x - lastControl.x, y: 2 * current.y - lastControl.y }
          : { ...current };
        const c2: Point = { x: num(), y: num() };
        const end: Point = { x: num(), y: num() };
        if (rel) {
          c2.x += current.x; c2.y += current.y;
          end.x += current.x; end.y += current.y;
        }
        flattenCubic(current, c1, c2, end, buffer, steps);
        current = end;
        lastControl = c2;
        break;
      }
      case 'Q':
      case 'q': {
        const rel = cmd === 'q';
        const c: Point = { x: num(), y: num() };
        const end: Point = { x: num(), y: num() };
        if (rel) {
          c.x += current.x; c.y += current.y;
          end.x += current.x; end.y += current.y;
        }
        flattenQuadratic(current, c, end, buffer, steps);
        current = end;
        lastControl = c;
        break;
      }
      case 'T':
      case 't': {
        const rel = cmd === 't';
        const c: Point = lastControl
          ? { x: 2 * current.x - lastControl.x, y: 2 * current.y - lastControl.y }
          : { ...current };
        const end: Point = { x: num(), y: num() };
        if (rel) {
          end.x += current.x; end.y += current.y;
        }
        flattenQuadratic(current, c, end, buffer, steps);
        current = end;
        lastControl = c;
        break;
      }
      case 'Z':
      case 'z': {
        if (buffer.length > 0) {
          const first = buffer[0];
          if (first.x !== current.x || first.y !== current.y) {
            buffer.push({ ...first });
          }
        }
        current = { ...subpathStart };
        flushSubpath(true);
        lastControl = null;
        break;
      }
      default: {
        throw new Error(`Comando SVG não suportado: '${cmd}'. Arcos (A/a) não são gerados pelo Potrace.`);
      }
    }
  }

  flushSubpath(false);
  return polylines;
}

function flattenCubic(p0: Point, p1: Point, p2: Point, p3: Point, out: Point[], steps: number): void {
  for (let i = 1; i <= steps; i++) {
    const t = i / steps;
    const u = 1 - t;
    const b0 = u * u * u;
    const b1 = 3 * u * u * t;
    const b2 = 3 * u * t * t;
    const b3 = t * t * t;
    out.push({
      x: b0 * p0.x + b1 * p1.x + b2 * p2.x + b3 * p3.x,
      y: b0 * p0.y + b1 * p1.y + b2 * p2.y + b3 * p3.y,
    });
  }
}

function flattenQuadratic(p0: Point, p1: Point, p2: Point, out: Point[], steps: number): void {
  for (let i = 1; i <= steps; i++) {
    const t = i / steps;
    const u = 1 - t;
    out.push({
      x: u * u * p0.x + 2 * u * t * p1.x + t * t * p2.x,
      y: u * u * p0.y + 2 * u * t * p1.y + t * t * p2.y,
    });
  }
}

export function extractSvgDimensions(svg: string): { width: number; height: number } {
  const widthMatch = svg.match(/\bwidth\s*=\s*"([\d.]+)/);
  const heightMatch = svg.match(/\bheight\s*=\s*"([\d.]+)/);
  if (widthMatch && heightMatch) {
    return { width: parseFloat(widthMatch[1]), height: parseFloat(heightMatch[1]) };
  }
  const viewBox = svg.match(/\bviewBox\s*=\s*"([^"]+)"/);
  if (viewBox) {
    const parts = viewBox[1].match(NUMBER_RE);
    if (parts && parts.length >= 4) {
      return { width: parseFloat(parts[2]), height: parseFloat(parts[3]) };
    }
  }
  return { width: 0, height: 0 };
}
