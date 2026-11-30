// Menu de ícones (R/03_layout.R)
// clicou num ícone: marca como ativo e avisa o server
$(document).on('click', '.sb-btn', function() {
  $('.sb-btn').removeClass('active');
  $(this).addClass('active');
  Shiny.setInputValue('tab_clicada', $(this).data('tab'), {priority: 'event'});
});
