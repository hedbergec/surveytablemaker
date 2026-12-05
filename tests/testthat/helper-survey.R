# Load the survey package before any test. It sets its options when it loads; if it first loaded inside a test that
# restores R's options afterwards (shiny::testServer does), its options would be gone for the tests after it.
loadNamespace("survey")
