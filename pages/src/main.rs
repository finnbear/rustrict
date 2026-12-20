use rustrict::{censor_and_analyze_pii, Censor, Type, WordBreak};
use web_sys::{
    wasm_bindgen::{JsCast, JsValue},
    window, Document, Event, HtmlInputElement, HtmlSelectElement, HtmlTextAreaElement, InputEvent,
    Url, UrlSearchParams,
};
use yew::{function_component, html, use_effect_with, Callback, Html};

/// Name of the query string parameter holding the input, so that it can be shared as a link.
const INPUT_PARAM: &str = "q";
/// Name of the query string parameter (and checkbox) for censoring PII.
const PII_PARAM: &str = "pii";

/// Types that can be censored (not [`Type::SPAM`]), with their query string parameter (and select
/// element id), label, and default severity, which together amount to [`Type::INAPPROPRIATE`].
const TYPES: [(Type, &str, &str, Severity); 5] = [
    (Type::PROFANE, "profane", "Profane", Severity::Mild),
    (Type::OFFENSIVE, "offensive", "Offensive", Severity::Mild),
    (Type::SEXUAL, "sexual", "Sexual", Severity::Mild),
    (Type::MEAN, "mean", "Mean", Severity::Severe),
    (Type::EVASIVE, "evasive", "Evasive", Severity::Off),
];

/// The minimum severity of a type that is censored.
#[derive(Copy, Clone, PartialEq)]
enum Severity {
    Off,
    Mild,
    Moderate,
    Severe,
}

impl Severity {
    const ALL: [Self; 4] = [Self::Off, Self::Mild, Self::Moderate, Self::Severe];

    fn value(self) -> &'static str {
        match self {
            Self::Off => "ignore",
            Self::Mild => "mild",
            Self::Moderate => "moderate",
            Self::Severe => "severe",
        }
    }

    fn label(self) -> &'static str {
        match self {
            Self::Off => "Ignore",
            Self::Mild => "Mild+",
            Self::Moderate => "Moderate+",
            Self::Severe => "Severe",
        }
    }

    fn from_value(value: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|s| s.value() == value)
    }

    fn levels(self) -> Type {
        match self {
            Self::Off => Type::NONE,
            Self::Mild => Type::MILD_OR_HIGHER,
            Self::Moderate => Type::MODERATE_OR_HIGHER,
            Self::Severe => Type::SEVERE,
        }
    }
}

/// Everything that can be shared as a link.
struct State {
    input: String,
    severities: [Severity; TYPES.len()],
    pii: bool,
}

impl State {
    fn threshold(&self) -> Type {
        TYPES
            .iter()
            .zip(self.severities)
            .fold(Type::NONE, |threshold, (&(typ, ..), severity)| {
                threshold | (typ & severity.levels())
            })
    }

    /// From the query string (missing or invalid parameters are the defaults).
    fn from_query() -> Self {
        let params = window()
            .and_then(|w| w.location().search().ok())
            .and_then(|search| UrlSearchParams::new_with_str(&search).ok());
        let get = |name: &str| params.as_ref().and_then(|p| p.get(name));
        Self {
            input: get(INPUT_PARAM).unwrap_or_default(),
            severities: TYPES.map(|(_, name, _, default)| {
                get(name)
                    .and_then(|value| Severity::from_value(&value))
                    .unwrap_or(default)
            }),
            pii: get(PII_PARAM).is_some_and(|value| value == "true"),
        }
    }

    /// Replaces (rather than pushes, so as not to flood the history) the query string, omitting
    /// defaults.
    fn to_query(&self) {
        let Some(window) = window() else {
            return;
        };
        let Some(url) = window
            .location()
            .href()
            .ok()
            .and_then(|href| Url::new(&href).ok())
        else {
            return;
        };
        let params = url.search_params();
        let set = |name: &str, value: Option<&str>| match value {
            Some(value) => params.set(name, value),
            None => params.delete(name),
        };
        set(
            INPUT_PARAM,
            Some(self.input.as_str()).filter(|i| !i.is_empty()),
        );
        for (&(_, name, _, default), severity) in TYPES.iter().zip(self.severities) {
            set(name, (severity != default).then_some(severity.value()));
        }
        set(PII_PARAM, self.pii.then_some("true"));
        if let Ok(history) = window.history() {
            let _ = history.replace_state_with_url(&JsValue::NULL, "", Some(&url.href()));
        }
    }

    /// From the input elements.
    fn from_elements(document: &Document) -> Self {
        Self {
            input: element::<HtmlInputElement>(document, INPUT_PARAM).value(),
            severities: TYPES.map(|(_, name, _, default)| {
                Severity::from_value(&element::<HtmlSelectElement>(document, name).value())
                    .unwrap_or(default)
            }),
            pii: element::<HtmlInputElement>(document, PII_PARAM).checked(),
        }
    }

    fn to_elements(&self, document: &Document) {
        element::<HtmlInputElement>(document, INPUT_PARAM).set_value(&self.input);
        for (&(_, name, ..), severity) in TYPES.iter().zip(self.severities) {
            element::<HtmlSelectElement>(document, name).set_value(severity.value());
        }
        element::<HtmlInputElement>(document, PII_PARAM).set_checked(self.pii);
    }

    /// Displays the analysis and censored output.
    fn analyze(&self, document: &Document) {
        let analysis_element = element::<web_sys::Element>(document, "analysis");
        let censored_element = element::<HtmlTextAreaElement>(document, "censored");
        if self.input.is_empty() {
            analysis_element.set_text_content(Some("N/A"));
            censored_element.set_value("");
            return;
        }
        let (pii_censored, pii) = censor_and_analyze_pii(&self.input);
        let uncensored = if self.pii {
            pii_censored.as_str()
        } else {
            self.input.as_str()
        };
        let mut censor = Censor::from_str(uncensored);
        censor.with_censor_threshold(self.threshold());
        let (censored, analysis) = censor.censor_and_analyze();
        let count = censor.total_matches();
        let detections = censor.detections();
        let width = rustrict::width_str(uncensored);
        let max_unbroken = rustrict::width_str_max_unbroken(uncensored, WordBreak::BreakAll);
        let result = format!("{analysis:?} (width={width}, max-unbroken={max_unbroken}, count={count}, detections={detections:?}, pii={pii:?})");
        // Text, not HTML, since the input may come from a shared link.
        analysis_element.set_text_content(Some(&result));
        censored_element.set_value(&censored);
    }
}

fn element<T: JsCast>(document: &Document, id: &str) -> T {
    document
        .get_element_by_id(id)
        .unwrap()
        .dyn_into::<T>()
        .unwrap()
}

fn document() -> Document {
    window().unwrap().document().unwrap()
}

/// Reads the input elements, then updates the query string and output.
fn update() {
    let document = document();
    let state = State::from_elements(&document);
    state.to_query();
    state.analyze(&document);
}

#[function_component(App)]
fn app() -> Html {
    let oninput = Callback::from(|_: InputEvent| update());
    let onchange = Callback::from(|_: Event| update());

    // Restore the state from a shared link.
    use_effect_with((), |_| {
        let document = document();
        let state = State::from_query();
        state.to_elements(&document);
        state.analyze(&document);
    });

    let control_style = "background-color: #2c3e50; color: white; border-width: 0;";
    html! {<>
        <h2>{"Rustrict"}</h2>
        <h3>{"Input"}</h3>
        <input
            id={INPUT_PARAM}
            class="form-control"
            {oninput}
            type="text"
            style={control_style}
        />
        <h3>{"Analysis"}</h3>
        <p id="analysis">{"N/A"}</p>
        <h3>{"Censor"}</h3>
        <div class="form-inline">
            {for TYPES.iter().map(|&(_, name, label, default)| html! {
                <div class="form-group" style="margin-right: 1rem; margin-bottom: 0.5rem;">
                    <label for={name} style="margin-right: 0.5rem;">{label}</label>
                    <select id={name} class="form-control" style={control_style} onchange={onchange.clone()}>
                        {for Severity::ALL.iter().map(|&severity| html! {
                            <option value={severity.value()} selected={severity == default}>
                                {severity.label()}
                            </option>
                        })}
                    </select>
                </div>
            })}
            <div class="checkbox" style="margin-bottom: 0.5rem;">
                <label>
                    <input id={PII_PARAM} type="checkbox" onchange={onchange.clone()}/>
                    {" PII"}
                </label>
            </div>
        </div>
        <h3>{"Output"}</h3>
        <textarea
            id="censored"
            class="form-control"
            rows="10"
            readonly={true}
            tabindex="-1"
            style="background-color: #2c3e50; resize: vertical; color: white; border-width: 0; user-select: none;"
        ></textarea>
    </>}
}

fn main() {
    yew::Renderer::<App>::new().render();
}
