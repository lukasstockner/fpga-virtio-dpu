use dpu_hal::eth::State;
use embassy_executor::Spawner;
use embassy_net::{Stack, StackResources};
use static_cell::StaticCell;

static ETH_STATE: StaticCell<State> = StaticCell::new();
static NET_RESOURCES: StaticCell<StackResources<16>> = StaticCell::new();

#[embassy_executor::task]
async fn eth_task(task: dpu_hal::eth::Driver<'static>) {
    task.run().await
}
#[embassy_executor::task]
async fn net_task(mut task: embassy_net::Runner<'static, dpu_hal::eth::Device<'static>>) {
    task.run().await
}

pub async fn setup(spawner: &Spawner, eth: dpu_hal::eth::Eth) -> Stack<'static> {
    let state = ETH_STATE.init(State::new());
    let mut eth = eth;
    eth.init().await;
    let (eth_driver, eth_device) = dpu_hal::eth::Driver::build(eth, state);
    spawner.spawn(eth_task(eth_driver).unwrap());

    let net_config = embassy_net::Config::dhcpv4(Default::default());
    let resources = NET_RESOURCES.init(StackResources::<16>::new());
    let (net, runner) = embassy_net::new(eth_device, net_config, resources, 0);
    spawner.spawn(net_task(runner).unwrap());

    net
}
