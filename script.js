const form = document.getElementById("passwordForm");

const result = document.getElementById("result");
const strengthValue = document.getElementById("strengthValue");
const strengthMessage = document.getElementById("strengthMessage");
const errorMessage = document.getElementById("errorMessage");
const analyzeBtn = document.getElementById("analyzeBtn");

form.addEventListener("submit", async function(event) {

    event.preventDefault();

    const password = document.getElementById("password").value;
    const category = document.getElementById("category").value;

    result.classList.add("hidden");
    errorMessage.textContent = "";

    if (!password || !category) {
        errorMessage.textContent = "Please enter a password and select a category.";
        return;
    }

    analyzeBtn.disabled = true;
    analyzeBtn.textContent = "Analyzing...";

    try {

        const response = await fetch("http://127.0.0.1:8000/predict", {

            method: "POST",

            headers: {
                "Content-Type": "application/json"
            },

            body: JSON.stringify({
                password: password,
                category: category
            })

        });

        const data = await response.json();

        if (!response.ok) {
            throw new Error(data.error || "Prediction failed.");
        }

        const strength = Number(data.predicted_strength);

        if (!Number.isFinite(strength)) {
            throw new Error("Invalid prediction received from server.");
        }

        strengthValue.textContent = strength.toFixed(2);

        if (strength < 5) {
            strengthMessage.textContent = "Weak Password";
        } else if (strength < 10) {
            strengthMessage.textContent = "Medium Password";
        } else {
            strengthMessage.textContent = "Strong Password";
        }

        result.classList.remove("hidden");

    } catch (error) {

        errorMessage.textContent =
            "Could not connect to the server. Please check the Backend.";

        console.error(error);

    } finally {

        analyzeBtn.disabled = false;
        analyzeBtn.textContent = "Analyze Password";

    }

});