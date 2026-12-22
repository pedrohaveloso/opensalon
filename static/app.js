const bookingFormSelector = "form[data-refresh-path]";

const autoRefreshSelector = 'meta[property="ihp-auto-refresh-id"]';

const faviconSelector = 'link[rel="icon"]';

const replacePage = window.transitionToNewPage;

const updateFavicon = (newPage) => {
  const current = document.head.querySelector(faviconSelector);
  const next = newPage.head.querySelector(faviconSelector);

  if (current?.href === next?.href) {
    return;
  }

  current?.remove();

  if (next) {
    document.head.append(document.importNode(next));
  }
};

window.transitionToNewPage = (newPage) => {
  if (newPage instanceof Document) {
    const keepsRefreshing = newPage.head.querySelector(autoRefreshSelector);

    if (!keepsRefreshing) {
      document.head.querySelector(autoRefreshSelector)?.remove();
    }

    document.title = newPage.title;
    updateFavicon(newPage);
  }

  replacePage(newPage);
};

window.TURBOLINKS_SCROLL_TO_TOP = true;

const refreshBookingForm = (form) => {
  const parameters = new URLSearchParams(new FormData(form));
  const scrollPosition = window.scrollY;

  document.addEventListener("turbolinks:load", () => window.scrollTo(0, scrollPosition), { once: true });
  window.Turbolinks.clearCache();
  window.Turbolinks.visit(`${form.dataset.refreshPath}?${parameters}`, { action: "replace" });
};

const moveCarousel = (button) => {
  const track = document.querySelector("[data-carousel-track]");
  const direction = Number(button.dataset.carouselStep);
  const slideCount = track.children.length;
  const currentSlide = Math.round(track.scrollLeft / track.clientWidth);
  const nextSlide = (currentSlide + direction + slideCount) % slideCount;

  track.scrollTo({ left: nextSlide * track.clientWidth, behavior: "smooth" });
};

const formatPhone = (text) => {
  const digits = text.replace(/\D/g, "").slice(0, 11);
  const areaCode = digits.slice(0, 2);
  const number = digits.slice(2);

  if (number === "") {
    return areaCode && `(${areaCode}`;
  }

  const prefixLength = number.length > 8 ? 5 : 4;
  const suffix = number.slice(prefixLength);

  return `(${areaCode}) ${number.slice(0, prefixLength)}${suffix && `-${suffix}`}`;
};

const positionAfterDigits = (text, digitCount) => {
  let position = 0;

  for (let digitsLeft = digitCount; digitsLeft > 0 && position < text.length; position += 1) {
    if (/\d/.test(text[position])) {
      digitsLeft -= 1;
    }
  }

  return position;
};

const maskPhone = (field) => {
  const digitsBeforeCaret = field.value.slice(0, field.selectionStart).replace(/\D/g, "").length;

  field.value = formatPhone(field.value);

  const caret = positionAfterDigits(field.value, digitsBeforeCaret);
  field.setSelectionRange(caret, caret);
};

document.addEventListener("input", (event) => {
  if (event.target.hasAttribute("data-phone")) {
    maskPhone(event.target);
  }
});

document.addEventListener("change", (event) => {
  const form = event.target.closest(bookingFormSelector);

  if (form && event.target.hasAttribute("data-refreshes-times")) {
    refreshBookingForm(form);
  }
});

document.addEventListener("keydown", (event) => {
  const form = event.target.closest(bookingFormSelector);

  if (form && event.key === "Enter" && event.target.hasAttribute("data-refreshes-on-enter")) {
    event.preventDefault();
    refreshBookingForm(form);
  }
});

document.addEventListener("click", (event) => {
  const refreshButton = event.target.closest("[data-refreshes-form]");

  if (refreshButton) {
    refreshBookingForm(refreshButton.form);
  }

  const carouselButton = event.target.closest("[data-carousel-step]");

  if (carouselButton) {
    moveCarousel(carouselButton);
  }
});
