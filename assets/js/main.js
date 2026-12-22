import "../css/main.scss";
import { Elm } from "../../frontend/Main.elm";

const flagsElement = document.getElementById("flags");
const flags = flagsElement ? JSON.parse(flagsElement.textContent) : {};
const app = Elm.Main.init({ flags });
app.ports.setBodyClass.subscribe((className) => {
    document.body.className = className;
});
