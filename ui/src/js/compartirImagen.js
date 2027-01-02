import { domToBlob } from "modern-screenshot";
import fuenteDeIconos from "bootstrap-icons/font/fonts/bootstrap-icons.woff2?url";

const SIN_CAPTURAR = "[data-sin-capturar]";

const comoDataUrl = (blob) =>
  new Promise((resolver, rechazar) => {
    const lector = new FileReader();
    lector.onload = () => resolver(lector.result);
    lector.onerror = () => rechazar(lector.error);
    lector.readAsDataURL(blob);
  });

let fuentes;
const cargarFuentes = () => {
  fuentes ??= fetch(fuenteDeIconos)
    .then((respuesta) => respuesta.blob())
    .then(comoDataUrl)
    .then(
      (url) => `@font-face { font-display: block; font-family: "bootstrap-icons"; src: url("${url}") format("woff2"); }`,
    )
    .catch(() => {
      fuentes = undefined;
      return "";
    });
  return fuentes;
};

const esTactil = () => window.matchMedia("(pointer: coarse)").matches;

const puedeCompartirArchivos = () =>
  Boolean(
    navigator.share &&
      navigator.canShare &&
      navigator.canShare({ files: [new File([""], "prueba.png", { type: "image/png" })] }),
  );

const puedeCopiarImagenes = () => Boolean(navigator.clipboard && navigator.clipboard.write && window.ClipboardItem);

const capturar = (elemento) =>
  cargarFuentes().then((cssText) =>
    domToBlob(elemento, {
      scale: 2,
      type: "image/png",
      font: { cssText },
      filter: (nodo) => !(nodo instanceof Element && nodo.matches(SIN_CAPTURAR)),
    }),
  );

const descargar = (blob, nombre) => {
  const url = URL.createObjectURL(blob);
  const enlace = document.createElement("a");
  enlace.href = url;
  enlace.download = `${nombre}.png`;
  enlace.click();
  setTimeout(() => URL.revokeObjectURL(url), 10000);
};

export const compartirImagen = ({ selector, nombre }, { alCopiar, registrar }) => {
  const elemento = document.querySelector(selector);
  if (!elemento) {
    registrar({ outcome: "failed", "error.type": "ElementoNoEncontrado" });
    return;
  }
  const imagen = capturar(elemento);

  const fallar = (metodo) => (err) => {
    if (err && err.name === "AbortError") {
      registrar({ outcome: "dismissed", method: metodo });
      return;
    }
    registrar({
      outcome: "failed",
      method: metodo,
      "error.type": String(err && err.name),
      "error.message": String(err && err.message),
    });
    imagen.then((blob) => {
      descargar(blob, nombre);
      registrar({ outcome: "downloaded" });
    });
  };

  if (esTactil() && puedeCompartirArchivos()) {
    imagen
      .then((blob) => navigator.share({ files: [new File([blob], `${nombre}.png`, { type: "image/png" })] }))
      .then(() => registrar({ outcome: "native" }), fallar("native"));
  } else if (puedeCopiarImagenes()) {
    navigator.clipboard
      .write([new ClipboardItem({ "image/png": imagen })])
      .then(() => {
        registrar({ outcome: "clipboard" });
        alCopiar();
      }, fallar("clipboard"));
  } else {
    imagen.then(
      (blob) => {
        descargar(blob, nombre);
        registrar({ outcome: "downloaded" });
      },
      fallar("download"),
    );
  }
};
