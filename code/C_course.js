// 先加载 models/C_course_data.js。与 code/C_course.R 使用同一份 broad 参数。
(function (root) {
  "use strict";
  const m = root.SteamLensCourseData;
  if (m?.version !== "C-course-broad-v1") throw new Error("请先加载配套的 C_course_data.js");
  const own = (obj, key) => Object.prototype.hasOwnProperty.call(obj, key);
  const optional = new Set(["fg_lang_ge10","fg_publishers","fg_developers","fg_final_usd"]);
  const required = Object.keys(m.examples[0]).filter(k => !optional.has(k));
  function predict(row) {
    if (!row || typeof row !== "object" || Array.isArray(row)) throw new TypeError("请传入一行表单对象");
    const missing = required.filter(k => !own(row,k) || row[k] === undefined);
    if (missing.length) throw new TypeError("请补齐字段 " + missing.join(", "));
    function val(key) {
      const x = row[key];
      if (x == null) return "";
      if (typeof x === "boolean") return String(+x);
      if (!["number","string"].includes(typeof x)) throw new TypeError(key+" 请传入单个值");
      return String(x).trim();
    }
    function num(key,lo=0,hi=1,integer=true) {
      const s = val(key), x = Number(s);
      if (!/^[0-9]+([.][0-9]+)?$/.test(s) || x<lo || x>hi || (integer && !Number.isInteger(x)))
        throw new RangeError(key+" 取值无效，范围 "+lo+" 至 "+hi);
      return x;
    }
    function items(key,sep) {
      if (!val(key)) return [];
      const a = val(key).split(sep).map(s=>s.trim());
      if (a.includes("") || new Set(a).size !== a.length) throw new RangeError(key+" 中有空项或重复项");
      return a;
    }
    const sum = (map,keys) => keys.reduce((acc,k)=>acc+(own(map,k)?map[k]:0),0);
    const yr = num("release_year",2015,2024), mo = num("T_release_month",1,12);
    const bin = val("T_price_bin"), cluster = val("genre_cluster");
    if (!own(m.bin,bin)) throw new RangeError("请核对 T_price_bin");
    if (!m.clusters.includes(cluster)) throw new RangeError("请核对 genre_cluster");
    const f = Object.fromEntries(m.flags.map(k=>[k,num(k)])), multi=f.fg_any_multi;
    if (!multi && (f.fg_coop || f.fg_online_coop || f.fg_online_pvp))
      throw new RangeError("合作或在线玩法与 fg_any_multi 冲突");
    const early = val("fg_early_access") ? num("fg_early_access") : 0;
    const langs = items("fg_languages","|"), genres = items("fg_genres",","), tags = items("fg_tags5","|");
    const n = langs.length, group = +(n>=10), zh = +langs.includes("Simplified Chinese");
    if (!n || n>103 || langs.some(s=>/[,，、；;｜]/.test(s))) throw new RangeError("fg_languages 请用 | 分隔 1 至 103 种语言");
    if (tags.length>5 || tags.some(s=>/[,，、；;｜]/.test(s))) throw new RangeError("fg_tags5 请用 | 分隔，最多 5 个标签");
    if (genres.some(s=>/[|，、；;｜]/.test(s))) throw new RangeError("fg_genres 请用英文逗号分隔");
    for (const [k,v] of Object.entries({fg_lang_count:n,fg_lang_ge10:group,fg_zh_cn:zh})) {
      if (val(k) && num(k,0,103)!==v) throw new RangeError(k+" 与语言列表不一致");
    }
    const audio = num("fg_audio_count",0,n);
    if (f.fg_zh_cn_audio && (!zh || !audio)) throw new RangeError("请核对简中配音和语言列表");
    const imputed = !val("fg_final_usd");
    const price = Math.log1p(imputed?m.median_usd[bin]:num("fg_final_usd",0.49,89.99,false))-1.5;
    const pub = val("fg_publishers"), known = own(m.publisher,pub), L = Math.log1p(n)-1.5;
    const features = {"(Intercept)":1,...f,fg_lang_ge10:group,"fg_lang_ge10:fg_any_multi":group*multi,
      "fg_any_multi:L":multi*L,early,genre_missing:+!genres.length,audio:Math.log1p(audio),
      voice:+(audio>0),same:+(pub!=="" && pub===val("fg_developers")),L,"I(L^2)":L*L,price,"I(price^2)":price*price};
    const score = Object.entries(features).reduce((s,[k,x])=>s+x*m.w[k],0) +
      m.year[yr]+m.month[mo]+m.bin[bin]+sum(m.language,langs)+sum(m.genre,genres)+sum(m.tag,tags)+
      (known?m.publisher[pub]:0);
    if (!Number.isFinite(score)) throw new Error("模型参数不完整，请检查版本");
    const probability = 1/(1+Math.exp(-(m.calibration[0]+m.calibration[1]*score)));
    const key = [yr,cluster,bin,group,multi,f.T_has_demo,f.platform_mac,f.platform_linux].join("|");
    const count = m.support[key] || 0;
    return {probability,threshold:m.threshold,prediction:+(score>=m.score_cut),score,score_cut:m.score_cut,
      known_publisher:known,matched_n:count,sparse:count<10,price_imputed:imputed,
      out_of_range:score<0 || score>100,lang_count:n,lang_ge10:group};
  }
  root.SteamLensCourse = Object.freeze({predict,version:m.version});
})(globalThis);
