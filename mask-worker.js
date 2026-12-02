"use strict";

importScripts("vendor/gdal3WebAssembly.js", "vendor/fflate.js");

const root = new URL("./", self.location.href);
const initialize = CModule({
  locateFile: name => new URL("vendor/" + name, root).href,
  preRun: [({ ENV }) => {
    Object.assign(ENV, {
      PROJ_LIB: "/usr/share/proj", GDAL_DATA: "/usr/share/gdal", PROJ_NETWORK: "OFF",
      GDAL_DISABLE_READDIR_ON_OPEN: "FALSE", GDAL_VRT_ENABLE_RAWRASTERBAND: "YES"
    });
  }]
});

const nodata = -9999;
let gdal, call, fs, policy, grid, catalog;

function xml(text) {
  return String(text).replaceAll("&", "&amp;").replaceAll("<", "&lt;").replaceAll(">", "&gt;");
}

function withOptions(args, read) {
  const strings = args.map(arg => {
    const bytes = gdal.lengthBytesUTF8(arg) + 1;
    const pointer = gdal._malloc(bytes);
    gdal.stringToUTF8(arg, pointer, bytes);
    return pointer;
  });
  const pointers = gdal._malloc((strings.length + 1) * 4);
  gdal.HEAPU32.set([...strings, 0], pointers / 4);
  try {
    return read(pointers);
  } finally {
    gdal._free(pointers);
    strings.forEach(ptr => gdal._free(ptr));
  }
}

function dataset(path, driver, use) {
  return withOptions([driver], drivers => {
    const handle = call("GDALOpenEx", "number", ["string","number","number","number","number"], [path, 0, drivers, 0, 0]);
    if (!handle) throw new Error("Could not read the " + driver + " dataset. Check its file format.");
    try {
      return use(handle);
    } finally {
      gdal._GDALClose(handle);
    }
  });
}

function info(handle, vector = false) {
  const prefix = vector ? "GDALVectorInfo" : "GDALInfo";
  return withOptions(vector ? ["-json", "-so", "-al"] : ["-json"], args => {
    const opts = gdal["_" + prefix + "OptionsNew"](args, 0);
    try {
      return JSON.parse(call(prefix, "string", ["number", "number"], [handle, opts]));
    } finally {
      gdal["_" + prefix + "OptionsFree"](opts);
    }
  });
}

function run(prefix, optionsClass, output, input, options, many = false) {
  withOptions(options, args => {
    const opts = gdal["_" + optionsClass + "OptionsNew"](args, 0);
    if (!opts) throw new Error("Could not configure geospatial processing.");
    const ptr = gdal._malloc(4);
    gdal.HEAPU32[ptr / 4] = input;
    try {
      const parameters = many ? [output, 0, 1, ptr, opts, 0]
        : prefix === "GDALRasterize" ? [output, 0, input, opts, 0] : [output, input, opts, 0];
      const result = call(prefix, "number", ["string", ...parameters.slice(1).map(() => "number")], parameters);
      if (!result) throw new Error("Could not process the mask or align coordinates.");
      gdal._GDALClose(result);
    } finally {
      gdal._free(ptr);
      gdal["_" + optionsClass + "OptionsFree"](opts);
    }
  });
}

function readBand(handle, band, type = "Float64") {
  const path = "/work/band.bin";
  run("GDALTranslate", "GDALTranslate", path, handle,
    ["-q", "-of", "ENVI", "-ot", type, "-b", String(band)]);
  const bytes = fs.readFile(path);
  return type === "Byte" ? bytes : new (type === "Float64" ? Float64Array : Float32Array)(bytes.buffer);
}

function georeference(details) {
  const crs = details.coordinateSystem?.wkt;
  const transform = details.geoTransform;
  const [width, height] = details.size;
  if (!crs || !transform) throw new Error("The GeoTIFF must have a coordinate reference system and affine transform.");
  return { crs, transform, width, height };
}

function writeRawVRT(path, ref, bands, { name, type, bytes, missing }) {
  const layers = bands.map(({ year, offset }, index) => [
    '<VRTRasterBand dataType="' + type + '" band="' + (index + 1) + '" subClass="VRTRawRasterBand">',
    year ? "<Description>y" + year + "</Description>" : "",
    missing === undefined ? "" : "<NoDataValue>" + missing + "</NoDataValue>",
    '<SourceFilename relativeToVRT="1">' + name + "</SourceFilename>",
    "<ImageOffset>" + offset + "</ImageOffset><PixelOffset>" + bytes + "</PixelOffset>",
    "<LineOffset>" + ref.width * bytes + "</LineOffset><ByteOrder>LSB</ByteOrder></VRTRasterBand>"
  ].join("")).join("");
  fs.writeFile(path, [
    '<VRTDataset rasterXSize="' + ref.width + '" rasterYSize="' + ref.height + '">',
    "<SRS>" + xml(ref.crs) + "</SRS><GeoTransform>" + ref.transform.join(",") + "</GeoTransform>",
    layers, "</VRTDataset>"
  ].join(""));
}

function targetGrid() {
  const [left, dx, , top, , dy] = grid.transform;
  return ["-te", left, top + dy * grid.height, left + dx * grid.width, top,
    "-ts", grid.width, grid.height].map(String);
}

function rasterMask(path, years, suitable, override) {
  return dataset(path, "GTiff", handle => {
    const details = info(handle);
    const ref = georeference(details);
    const bands = details.bands;
    if (bands.length > 120 || ref.width * ref.height > 20_000_000) {
      throw new Error("Use a GeoTIFF with up to 120 bands and 20 million cells per band.");
    }
    if (!Number.isFinite(suitable)) throw new Error("Enter a finite suitable class value.");
    const labels = override ? override.split(/[,\s]+/) : bands.map(band => band.description || "");
    let indices = [1];
    if (bands.length > 1) {
      if (labels.length !== bands.length || labels.some(label => !/^y?\d{4}$/i.test(label))) {
        throw new Error("Label each annual band yYYYY or enter all band years in file order.");
      }
      const mapping = new Map(labels.map((label, i) => [Number(label.slice(-4)), i + 1]));
      if (mapping.size !== labels.length) throw new Error("Annual band years must be unique.");
      const missing = years.filter(year => !mapping.has(year));
      if (missing.length) throw new Error("The annual mask is missing " + missing.join(", ") + ".");
      indices = years.map(year => mapping.get(year));
    }
    return indices.map(index => {
      const values = readBand(handle, index);
      const validity = readBand(handle, "mask," + index, "Byte");
      const binary = Uint8Array.from(validity, (valid, i) => Number(Boolean(valid) && values[i] === suitable));
      fs.writeFile("/work/binary.bin", binary);
      writeRawVRT("/work/binary.vrt", ref, [{ offset: 0 }], { name: "binary.bin", type: "Byte", bytes: 1 });
      dataset("/work/binary.vrt", "VRT", src => {
        run("GDALWarp", "GDALWarpApp", "/work/aligned.tif", src, [
          "-q", "-overwrite", "-of", "GTiff", "-t_srs", grid.crs, "-r", "max", ...targetGrid()
        ], true);
      });
      return dataset("/work/aligned.tif", "GTiff", src => readBand(src, 1, "Byte"));
    });
  });
}

function polygonMask(bytes) {
  const extensions = [".shp", ".shx", ".dbf", ".prj"];
  let size = 0;
  let entries = 0;
  const files = fflate.unzipSync(bytes, { filter(entry) {
    size += entry.originalSize;
    entries += 1;
    if (size > 75 * 1024 ** 2 || entries > 100) throw new Error("The ZIP archive exceeds the shapefile limits.");
    return !entry.name.endsWith("/") && !entry.name.split("/").some(part => part.startsWith(".") || part === "__MACOSX");
  }});
  const shapefile = Object.keys(files).filter(name => /\.shp$/i.test(name));
  if (shapefile.length !== 1) throw new Error("Include exactly one polygon shapefile in the ZIP.");
  const stem = shapefile[0].slice(0, -4);
  for (const extension of extensions) {
    const names = Object.keys(files).filter(name => name.slice(0, -4) === stem && name.slice(-4).toLowerCase() === extension);
    if (names.length !== 1) throw new Error("Include .shp, .shx, .dbf and .prj files in the ZIP.");
    fs.writeFile("/work/shape" + extension, files[names[0]]);
  }
  dataset("/work/shape.shp", "ESRI Shapefile", src => {
    const layer = info(src, true).layers[0];
    const geometric = layer?.geometryFields?.[0];
    if (!geometric?.coordinateSystem?.wkt || !/Polygon/i.test(geometric.type) ||
        !layer.featureCount || layer.featureCount > 25000) {
      throw new Error("Use a georeferenced polygon shapefile with up to 25,000 features.");
    }
    run("GDALVectorTranslate", "GDALVectorTranslate", "/work/projected.gpkg", src,
      ["-f", "GPKG", "-t_srs", grid.crs], true);
  });
  dataset("/work/projected.gpkg", "GPKG", src => {
    run("GDALRasterize", "GDALRasterize", "/work/aligned.tif", src,
      ["-of", "GTiff", "-ot", "Byte", "-init", "0", "-burn", "1", "-at", ...targetGrid()]);
  });
  return [dataset("/work/aligned.tif", "GTiff", src => readBand(src, 1, "Byte"))];
}

async function fetchFile(file, path) {
  const response = await fetch(new URL("data/" + file, root));
  if (!response.ok) throw new Error("Could not download " + file + ".");
  fs.writeFile(path, new Uint8Array(await response.arrayBuffer()));
}

function emptyWork() {
  for (const path of fs.readdir("/work").filter(name => name !== "." && name !== "..")) {
    fs.unlink("/work/" + path);
  }
}

async function setup() {
  gdal = await initialize;
  call = gdal.ccall.bind(gdal);
  fs = gdal.FS;
  gdal._GDALAllRegister();
  gdal._GDALSetCacheMax(32 * 1024 ** 2);
  fs.mkdir("/work");
  await fetchFile("high5_range_50km_mask.tif", "/work/footprint.tif");
  dataset("/work/footprint.tif", "GTiff", src => {
    grid = georeference(info(src));
    policy = readBand(src, 1, "Byte");
  });
  emptyWork();
  const response = await fetch(new URL("data/catalog.json", root));
  if (!response.ok) throw new Error("The public data catalog could not be loaded.");
  catalog = await response.json();
}

async function exportRisk(asset, years, masks, send) {
  const bandSize = grid.width * grid.height;
  const result = new Float32Array(bandSize * years.length);
  const sources = catalog[asset].filter(batch => batch.years.some(year => years.includes(year)));
  for (const [i, batch] of sources.entries()) {
    send({ status: "Reading risk data " + (i + 1) + " of " + sources.length + "…" });
    await fetchFile(batch.file, "/work/risk.tif");
    dataset("/work/risk.tif", "GTiff", src => {
      for (const year of batch.years) {
        const position = years.indexOf(year);
        if (position < 0) continue;
        const risk = readBand(src, batch.years.indexOf(year) + 1, "Float32");
        const eligible = masks.length === 1 ? masks[0] : masks[position];
        for (let cell = 0; cell < bandSize; cell++) {
          if (policy[cell] !== 1 || !eligible[cell]) risk[cell] = nodata;
        }
        result.set(risk, position * bandSize);
      }
    });
    fs.unlink("/work/risk.tif");
  }
  send({ status: "Writing GeoTIFF…" });
  fs.writeFile("/work/result.bin", new Uint8Array(result.buffer));
  writeRawVRT("/work/result.vrt", grid, years.map((year, i) => ({ year, offset: i * bandSize * 4 })),
    { name: "result.bin", type: "Float32", bytes: 4, missing: nodata });
  dataset("/work/result.vrt", "VRT", src => {
    run("GDALTranslate", "GDALTranslate", "/work/result.tif", src, ["-q", "-of", "GTiff",
      "-co", "TILED=YES", "-co", "COMPRESS=DEFLATE", "-co", "PREDICTOR=3", "-co", "INTERLEAVE=BAND"]);
  });
  return fs.readFile("/work/result.tif");
}

async function process({ file, asset, years, suitable, override, action }, send) {
  if (!catalog) await setup();
  const available = new Set(catalog[asset]?.flatMap(batch => batch.years));
  if (years.length === 0 || years.some(year => !available.has(year))) throw new Error("Choose an available time period.");
  let masks = [policy];
  if (file) {
    if (file.size > 25 * 1024 ** 2) throw new Error("The mask exceeds 25 MiB.");
    const bytes = new Uint8Array(await file.arrayBuffer());
    if (/\.zip$/i.test(file.name)) {
      masks = polygonMask(bytes);
    } else {
      fs.writeFile("/work/mask.tif", bytes);
      masks = rasterMask("/work/mask.tif", years, suitable, override);
    }
  }
  const union = new Uint8Array(policy.length);
  let count = 0;
  for (let cell = 0; cell < policy.length; cell++) {
    if (policy[cell] === 1 && masks.some(mask => mask[cell])) {
      union[cell] = 1;
      count++;
    }
  }
  if (!count) throw new Error("The mask has no overlap with the High-5 50 km footprint.");
  send({ footprint: { width: grid.width, height: grid.height, policy, union, count } });
  if (action === "download") {
    const bytes = await exportRisk(asset, years, masks, send);
    send({ bytes }, [bytes.buffer]);
  }
}

self.onmessage = async ({ data }) => {
  const send = (message, transfer) => self.postMessage(message, transfer ?? []);
  try {
    await process(data, send);
    send({ done: true });
  } catch (error) {
    send({ error: error.message || String(error) });
  } finally {
    if (fs?.analyzePath("/work").exists) emptyWork();
  }
};
