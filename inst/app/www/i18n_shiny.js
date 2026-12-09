$(document).ready(function() {
    // The translations are part of the app, they are served from the www folder
    $.getJSON("www/i18n_locales.json", function(data) {
        i18next.init({
            lng: "en",
            resources: data
        }, function(err, t) {
            jqueryI18next.init(i18next, $);
            $("html").localize();
        });
    })
})
