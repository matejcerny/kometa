// Progressive enhancement only: the page must read fine without this file.
(() => {
  "use strict";

  const RESET_AFTER_MS = 2000;
  const COPY_SHORTCUT = /Mac|iPhone|iPad/.test(navigator.userAgent) ? "⌘C" : "Ctrl+C";

  const copyWithFallback = (text) => {
    const field = document.createElement("textarea");
    field.value = text;
    field.setAttribute("readonly", "");
    field.style.position = "fixed";
    field.style.opacity = "0";
    document.body.append(field);
    field.select();
    const copied = document.execCommand("copy");
    field.remove();
    return copied ? Promise.resolve() : Promise.reject(new Error("Copy command failed"));
  };

  const copyText = (text) =>
    navigator.clipboard && window.isSecureContext
      ? navigator.clipboard.writeText(text).catch(() => copyWithFallback(text))
      : copyWithFallback(text);

  // Lets the reader copy by hand when the clipboard is unavailable.
  const selectContents = (element) => {
    const range = document.createRange();
    range.selectNodeContents(element);
    const selection = window.getSelection();
    selection.removeAllRanges();
    selection.addRange(range);
  };

  const initCopyButton = (button) => {
    const target = document.getElementById(button.dataset.copyTarget);
    if (!target) return;

    const label = button.querySelector("[data-copy-label]");
    const idleText = label ? label.textContent : "";
    let resetTimer;

    const show = (text, copied) => {
      if (label) label.textContent = text;
      button.classList.toggle("is-copied", copied);
      clearTimeout(resetTimer);
      resetTimer = setTimeout(() => {
        if (label) label.textContent = idleText;
        button.classList.remove("is-copied");
      }, RESET_AFTER_MS);
    };

    button.addEventListener("click", () => {
      copyText(target.textContent.trim()).then(
        () => show("Copied", true),
        () => {
          selectContents(target);
          show(`Press ${COPY_SHORTCUT}`, false);
        },
      );
    });

    button.hidden = false;
  };

  document.querySelectorAll("[data-copy-target]").forEach(initCopyButton);

  const initReveal = () => {
    const elements = document.querySelectorAll(".reveal");
    const motionAllowed = window.matchMedia("(prefers-reduced-motion: no-preference)").matches;
    if (!elements.length || !motionAllowed || !("IntersectionObserver" in window)) return;

    const observer = new IntersectionObserver(
      (entries) => {
        entries.forEach((entry) => {
          if (!entry.isIntersecting) return;
          entry.target.classList.add("is-revealed");
          observer.unobserve(entry.target);
        });
      },
      { rootMargin: "0px 0px -48px 0px" },
    );

    document.documentElement.classList.add("has-reveal");
    elements.forEach((element) => observer.observe(element));
  };

  initReveal();

  const initHeroRotation = () => {
    const title = document.querySelector(".hero__title");
    const slides = title ? [...title.querySelectorAll(".hero__slide")] : [];
    const motionAllowed = window.matchMedia("(prefers-reduced-motion: no-preference)").matches;
    if (slides.length < 2 || !motionAllowed) return;

    let current = 0;
    title.addEventListener("animationend", (event) => {
      if (event.animationName !== "hero-underline") return;
      const next = (current + 1) % slides.length;
      slides.forEach((slide) => slide.classList.remove("is-active", "is-entering", "is-leaving"));
      slides[current].classList.add("is-leaving");
      slides[next].classList.add("is-active", "is-entering");
      current = next;
    });
    title.classList.add("is-rotating");
  };

  initHeroRotation();
})();
