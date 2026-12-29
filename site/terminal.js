// Plays the terminal demo. Without this file the full transcript shows.
(() => {
  "use strict";

  const reducedMotion = window.matchMedia("(prefers-reduced-motion: reduce)");
  if (reducedMotion.matches || !("IntersectionObserver" in window)) return;

  const TYPE_MS = 28;
  const BEFORE_TYPING_MS = 500;
  const AFTER_TYPING_MS = 350;
  const WORK_MS = 1100;
  const AFTER_SHOW_MS = 700;
  const SPINNER_MS = 80;
  const SPINNER_FRAMES = ["⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"];

  const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

  // Untyped text stays in place, transparent, so the window never changes size.
  const prepareTyping = (step) => {
    const target = step.querySelector("[data-type]");
    const text = target.textContent;
    const typed = document.createElement("span");
    const caret = document.createElement("span");
    const untyped = document.createElement("span");
    caret.className = "terminal__caret";
    caret.setAttribute("aria-hidden", "true");
    untyped.className = "terminal__untyped";
    target.replaceChildren(typed, caret, untyped);

    const show = (count) => {
      typed.textContent = text.slice(0, count);
      untyped.textContent = text.slice(count);
    };
    show(text.length);
    return { length: text.length, show };
  };

  const initTerminal = (terminal) => {
    const steps = [...terminal.querySelectorAll("[data-step]")];
    const replay = terminal.querySelector("[data-terminal-replay]");
    const typings = new Map(
      steps.filter((step) => step.dataset.step === "type").map((step) => [step, prepareTyping(step)]),
    );
    let run = 0;
    let spinner;

    const stopSpinner = () => {
      clearInterval(spinner);
      terminal.querySelectorAll("[data-status]").forEach((status) => {
        status.textContent = status.dataset.status;
      });
    };

    terminal.querySelectorAll("[data-status]").forEach((status) => {
      status.dataset.status = status.textContent;
    });

    const setState = (pending) => {
      stopSpinner();
      steps.forEach((step) => {
        step.classList.toggle("is-pending", pending);
        step.classList.remove("is-typing", "is-working");
      });
      typings.forEach((typing) => typing.show(pending ? 0 : typing.length));
    };

    const type = async (step, isCurrent) => {
      const typing = typings.get(step);
      step.classList.add("is-typing");
      await sleep(BEFORE_TYPING_MS);
      for (let count = 1; count <= typing.length; count += 1) {
        if (!isCurrent()) return;
        typing.show(count);
        await sleep(TYPE_MS + Math.random() * TYPE_MS);
      }
      await sleep(AFTER_TYPING_MS);
      step.classList.remove("is-typing");
    };

    const work = async (step) => {
      const status = step.querySelector("[data-status]");
      let frame = 0;
      step.classList.add("is-working");
      status.textContent = SPINNER_FRAMES[0];
      spinner = setInterval(() => {
        frame = (frame + 1) % SPINNER_FRAMES.length;
        status.textContent = SPINNER_FRAMES[frame];
      }, SPINNER_MS);
      await sleep(WORK_MS);
      stopSpinner();
      step.classList.remove("is-working");
    };

    const play = async () => {
      run += 1;
      const current = run;
      const isCurrent = () => current === run;
      replay.hidden = true;
      setState(true);

      for (const step of steps) {
        if (!isCurrent()) return;
        step.classList.remove("is-pending");
        if (step.dataset.step === "type") await type(step, isCurrent);
        else if (step.dataset.step === "work") await work(step);
        else await sleep(AFTER_SHOW_MS);
      }

      if (isCurrent()) replay.hidden = false;
    };

    const showAll = () => {
      run += 1;
      setState(false);
    };

    const observer = new IntersectionObserver(
      (entries) => {
        if (!entries.some((entry) => entry.isIntersecting)) return;
        observer.disconnect();
        play();
      },
      { threshold: 0.25 },
    );

    replay.addEventListener("click", play);

    // Tabbing into scrollable output would focus text that is still hidden.
    terminal.addEventListener("focusin", (event) => {
      if (event.target === replay || !event.target.matches(":focus-visible")) return;
      observer.disconnect();
      showAll();
      replay.hidden = false;
    });

    reducedMotion.addEventListener("change", (event) => {
      if (!event.matches) return;
      observer.disconnect();
      showAll();
      replay.hidden = true;
    });

    setState(true);
    observer.observe(terminal);
  };

  document.querySelectorAll("[data-terminal]").forEach(initTerminal);
})();
