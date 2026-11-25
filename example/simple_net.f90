program simple_net
  use julienne_m, only : string_t
  use fiats_m, only : neural_network_t, tensor_t
  implicit none
    type(neural_network_t) simple_net
    integer, parameter :: nodes_per_layer(*) = [2, 2, 2]
    integer, parameter :: max_n = maxval(nodes_per_layer), layers = size(nodes_per_layer)
    real, parameter :: identity(*,*,*) = &
      reshape([real:: [1,0], [0,1], [1,0], [0,1]], [max_n, max_n, layers-1])

    simple_net = neural_network_t( &
      nodes = nodes_per_layer, &
      weights = identity, & 
      biases = reshape([real:: [0,0], [0,0], [0,0]], [max_n, layers-1]), &
      metadata = [string_t("Simple_Net"), string_t("John Doe"), string_t("2026-11-21"), string_t("relu"), string_t("false")] &
    )

    block
      integer i
      associate(outputs => simple_net%infer([tensor_t([.2,.3])]))
        do i = 1, size(outputs)
          print *, outputs(i)%values()
        end do
      end associate
    end block
end program simple_net
