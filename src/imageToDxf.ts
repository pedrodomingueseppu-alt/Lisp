import { trace, type PotraceOptions } from 'potrace';
import { writeDxf, type Polyline, type Point } from './dxfWriter';
import { parseSvgPaths, extractSvgDimensions } from './svgToPolylines';

export interface ImageToDxfOptions {
  threshold?: number;
  turdSize?: number;
  alphaMax?: number;
  optTolerance?: number;
  optCurve?: boolean;
  blackOnWhite?: boolean;
  turnPolicy?: PotraceOptions['turnPolicy'];

  scale?: number;
  flipY?: boolean;
  curveSteps?: number;
  layer?: string;
}

export async function imageToDxf(
  input: string | Buffer,
  options: ImageToDxfOptions = {},
): Promise<string> {
  const polylines = await imageToPolylines(input, options);
  return writeDxf(polylines, { defaultLayer: options.layer ?? '0' });
}

export async function imageToPolylines(
  input: string | Buffer,
  options: ImageToDxfOptions = {},
): Promise<Polyline[]> {
  const traceOptions: PotraceOptions = {
    threshold: options.threshold ?? 128,
    turdSize: options.turdSize ?? 2,
    alphaMax: options.alphaMax ?? 1,
    optCurve: options.optCurve ?? true,
    optTolerance: options.optTolerance ?? 0.2,
    blackOnWhite: options.blackOnWhite ?? true,
    turnPolicy: options.turnPolicy ?? 'minority',
  };

  const svg = await traceAsync(input, traceOptions);
  const { height } = extractSvgDimensions(svg);
  const flipY = options.flipY ?? true;
  const scale = options.scale ?? 1;

  const raw = parseSvgPaths(svg, { curveSteps: options.curveSteps });
  return raw.map((pl) => ({
    closed: pl.closed,
    layer: options.layer,
    points: pl.points.map<Point>((p) => ({
      x: p.x * scale,
      y: (flipY ? height - p.y : p.y) * scale,
    })),
  }));
}

function traceAsync(input: string | Buffer, opts: PotraceOptions): Promise<string> {
  return new Promise((resolve, reject) => {
    trace(input, opts, (err, svg) => {
      if (err) reject(err);
      else resolve(svg);
    });
  });
}
