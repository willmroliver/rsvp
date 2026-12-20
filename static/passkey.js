const bytes = (text) =>
  Uint8Array.from(atob(text.replace(/-/g, "+").replace(/_/g, "/")), (c) =>
    c.charCodeAt(0),
  );

const text = (buffer) =>
  buffer
    ? btoa(String.fromCharCode(...new Uint8Array(buffer)))
        .replace(/\+/g, "-")
        .replace(/\//g, "_")
        .replace(/=+$/, "")
    : null;

const fields = {
  create: ["attestationObject", "clientDataJSON"],
  get: ["authenticatorData", "clientDataJSON", "signature", "userHandle"],
};

const options = ({ passkey, challenge, rp, user, name, credentials }) =>
  passkey === "create"
    ? {
        challenge: bytes(challenge),
        rp: { id: rp, name: rp },
        user: { id: new TextEncoder().encode(user), name, displayName: name },
        pubKeyCredParams: [{ type: "public-key", alg: -7 }],
        authenticatorSelection: { residentKey: "required" },
        attestation: "none",
      }
    : {
        challenge: bytes(challenge),
        rpId: rp,
        allowCredentials: (credentials || "")
          .split(" ")
          .filter(Boolean)
          .map((id) => ({ type: "public-key", id: bytes(id) })),
      };

document.querySelectorAll("form[data-passkey]").forEach((form) => {
  if (window.PublicKeyCredential) return;
  form.querySelector("[data-unsupported]").hidden = false;
  form.querySelector("button").disabled = true;
});

document.addEventListener("submit", async (event) => {
  const form = event.target.closest("form[data-passkey]");
  if (!form || !window.PublicKeyCredential) return;
  event.preventDefault();
  const { response } = await navigator.credentials[form.dataset.passkey]({
    publicKey: options(form.dataset),
  });
  form.querySelector("[data-response]").value = JSON.stringify(
    Object.fromEntries(
      fields[form.dataset.passkey].map((key) => [key, text(response[key])]),
    ),
  );
  form.submit();
});
