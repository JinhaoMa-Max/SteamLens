// 先加载 models/C_payload.js。输入字段与 A 的表单数据框一致。
(function (root) {
  "use strict";
  const m = root.SteamLensCData;
  if (!m || m.version !== "C-M2-v1" || m.model !== "M2") {
    throw new Error("请先加载配套的 models/C_payload.js");
  }
  function predict(row) {
    if (!row || typeof row !== "object" || Array.isArray(row)) {
      throw new TypeError("请传入一行表单对象");
    }
    let eta = m.intercept;
    const key = m.fields.map(field => {
      const value = row[field];
      const text = typeof value === "boolean" ? String(Number(value)) : String(value);
      const choices = m.weights[field];
      if (!["number", "string", "boolean"].includes(typeof value) ||
          !Object.prototype.hasOwnProperty.call(choices, text)) {
        throw new RangeError(field + " 取值无效，可选 " + Object.keys(choices).join(", "));
      }
      eta += choices[text];
      return text;
    }).join("|");
    const probability = 1 / (1 + Math.exp(-eta));
    const matched_n = m.support[key] || 0;
    return { probability, threshold: m.threshold,
      prediction: Number(probability >= m.threshold),
      matched_n, sparse: matched_n < m.min_support };
  }
  root.SteamLensC = Object.freeze({ predict });
})(globalThis);
